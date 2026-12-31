# enaproce(): resultados de la ENAPROCE. Las muestras (data-raw/muestras_enaproce.R) tienen cifras
# inventadas con la forma de los libros de Excel del INEGI: los cuatro de todo el pais y los de unas
# entidades, de las dos ediciones.

# Resultado de una llamada y sus mensajes, sin el salto de linea final.
con_mensajes <- function(llamada) {
  mensajes <- testthat::capture_messages(datos <- llamada)
  list(datos = datos, mensajes = sub("\n$", "", mensajes))
}
# Solo el resultado
callada <- function(...) suppressMessages(enaproce(...))
# Solo el error, sin descargar nada
error <- function(...) tryCatch(enaproce(...), error = conditionMessage)
# Los mensajes que salen siempre
aviso_forma <- paste(
  "El INEGI publica la tabla \"%s\" en Excel, con una columna por variable. enaproce() la devuelve con una fila por",
  "cifra, con sus l\u00edmites de confianza y su coeficiente de variaci\u00f3n."
)
aviso_varias <- paste(
  "El INEGI publica estas tablas en Excel, con una columna por variable. enaproce() las devuelve con una fila por",
  "cifra, con sus l\u00edmites de confianza y su coeficiente de variaci\u00f3n."
)
aviso_claves <- paste(
  "El INEGI no da claves a las variables de 2015: enaproce() las arma como las de 2018, con la columna y el n\u00famero de",
  "la tabla. La misma clave puede ser otra variable en 2018."
)
aviso_sectores <- paste(
  "No sumes los sectores estrat\u00e9gicos de una entidad: una empresa puede estar en varios. El INEGI no publica el total",
  "por entidad."
)

# Registro -------------------------------------------------------------------------

test_that("el registro tiene las bases y las tablas de las dos ediciones", {
  bases <- enaproce_ediciones()
  expect_identical(bases$year, rep(c(2015L, 2018L), each = 5))
  expect_identical(bases$base, rep(c("micro", "tamano", "sector", "grandes", "entidad"), 2))
  # Su archivo y su tamaño salen del listado del INEGI
  expect_match(bases$url, "/contenidos/programas/enaproce/(2015|2018)/tabulados/[A-Za-z0-9_]+[.](xlsx|zip)$")
  expect_identical(anyDuplicated(bases$url), 0L)
  expect_true(all(bases$bytes > 2e5))
  expect_false(any(grepl("[.]$", c(bases$titulo, bases$aviso))))
  expect_identical(bases$base[nzchar(bases$aviso)], rep(c("grandes", "entidad"), 2))

  cuadros <- registro_tabla("enaproce_cuadros")
  expect_identical(c(table(paste(cuadros$year, cuadros$grupo))), c(
    "2015 micro" = 64L, "2015 mipymes" = 81L, "2018 micro" = 72L, "2018 mipymes" = 96L
  ))
  expect_identical(anyDuplicated(cuadros[c("year", "grupo", "tabla")]), 0L)
  expect_true(all(nzchar(cuadros$titulo) & nzchar(cuadros$tema)))
  expect_match(cuadros$anios, "^201[3-8](-201[3-8])?$")
  # Las claves van como las escribe la función
  expect_identical(enaproce_clave_tabla(cuadros$tabla), cuadros$tabla)
  # El título no lleva la clasificación de una base ni el año, que va aparte
  expect_false(any(grepl("por (tama\u00f1o de empresa|gran sector|sectores estrat\u00e9gicos)", cuadros$titulo)))
  expect_false(any(grepl("[.,] *201[0-9]$", cuadros$titulo)))

  sectores <- registro_tabla("enaproce_sectores")
  expect_identical(sectores$clave, c(sprintf("%02d", 1:16), "RE"))
  expect_identical(anyDuplicated(normalizar_texto(sectores$nombre)), 0L)
})

test_that("cada correcci\u00f3n del registro dice qu\u00e9 trae el archivo", {
  lista <- registro_tabla("enaproce_correcciones")
  expect_identical(nrow(lista), 30L)
  expect_identical(unique(paste(lista$year, lista$entidad, lista$tabla)), "2015 08 12")
  expect_identical(anyDuplicated(lista[c("variable", "sector")]), 0L)
  expect_false(anyNA(as.numeric(c(lista$publicado, lista$correcto))))
  expect_true(all(lista$publicado != lista$correcto))
  expect_match(lista$trae, "^las remuneraciones de la tabla")
})

test_that("bases_importinegi() lista las cinco bases de cada edici\u00f3n", {
  bases <- bases_importinegi("enaproce")
  expect_identical(bases$year, rep(c(2015L, 2018L), each = 5))
  expect_identical(bases$descripcion[c(1, 2, 6, 10)], c(
    "Microempresas, por regi\u00f3n (64 tablas)", "Micro, peque\u00f1as y medianas empresas, por tama\u00f1o (81 tablas)",
    "Microempresas (72 tablas)", "Peque\u00f1as y medianas empresas, por entidad y sector estrat\u00e9gico (96 tablas)"
  ))
  expect_identical(bases$cobertura, rep(rep(c("nacional", "por entidad"), c(4, 1)), 2))
  expect_identical(unique(bases$formato), "xlsx")
  expect_identical(bases$tamano_mb, c(0.3, 0.3, 0.3, 0.3, 9.8, 0.4, 0.5, 0.6, 0.5, 24.9))
  expect_identical(bases_importinegi("ENAPROCE()", 2018)$base, bases$base[6:10])
})

# Validacion -----------------------------------------------------------------------

test_that("enaproce() valida el a\u00f1o y dice en qu\u00e9 edici\u00f3n est\u00e1n sus datos", {
  expect_match(error(), "Falta indicar el a\u00f1o en `year`", fixed = TRUE)
  expect_match(error(2020, "micro", tabla = "1"), "^`year = 2020` no est\u00e1 disponible. A\u00f1os disponibles en enaproce")
  for (year in c(2013, 2014)) {
    expect_match(error(year, "micro", tabla = "1"), paste0("Los datos de ", year, " est\u00e1n en la edici\u00f3n de 2015. A\u00f1os"))
  }
  for (year in c(2016, 2017)) {
    expect_match(error(year, "micro", tabla = "1"), paste0("Los datos de ", year, " est\u00e1n en la edici\u00f3n de 2018. A\u00f1os"))
  }
  expect_match(error(c(2015, 2018), "micro", tabla = "1"), "un solo valor", fixed = TRUE)
})

test_that("enaproce() pide la base y reconoce lo que se escribi\u00f3 en su lugar", {
  opciones <- paste0(
    "Las bases son \"micro\" (microempresas), \"tamano\" (por tama\u00f1o), \"sector\" (por sector), \"grandes\" (empresas ",
    "grandes) y \"entidad\" (PyMES por entidad y sector estrat\u00e9gico)."
  )
  expect_identical(error(2018), paste("Falta indicar la base en `base`.", opciones))
  expect_identical(error(2018, NA), error(2018))
  expect_identical(error(2018, c("micro", "tamano")), paste("`base` debe ser una sola.", opciones))
  expect_identical(
    error(2018, "17"), paste("`base = \"17\"` no es una base. Si es la tabla, va en `tabla`: tabla = \"17\".", opciones)
  )
  expect_match(error(2018, "\u00edndice"), "Si es la tabla, va en `tabla`: tabla = \"\u00edndice\".", fixed = TRUE)
  expect_identical(
    error(2018, "Jalisco"),
    paste("`base = \"Jalisco\"` no es una base. Si es la entidad, va en `estado`, con `base = \"entidad\"`.", opciones)
  )
  expect_identical(error(2018, "estatal"), paste("`base = \"estatal\"` no es una opci\u00f3n v\u00e1lida.", opciones))
  # Con acentos y mayúsculas
  expect_identical(callada(2018, "TAMA\u00d1O", tabla = "indice"), callada(2018, "tamano", tabla = "indice"))
})

test_that("enaproce() pide la tabla y dice si se escribi\u00f3 en `estado`", {
  indice <- paste(
    "La base \"tamano\" de 2018 tiene 96 tablas: enaproce(2018, \"tamano\", tabla = \"indice\") da la clave y el",
    "contenido de cada una."
  )
  expect_identical(error(2018, "tamano"), paste("Falta indicar la tabla en `tabla`.", indice))
  for (vacia in list(NULL, NA, character())) {
    expect_identical(error(2018, "tamano", tabla = vacia), error(2018, "tamano"))
  }
  expect_identical(error(2018, "tamano", "Jalisco"), error(2018, "tamano"))
  expect_identical(
    error(2018, "tamano", "17"),
    paste(error(2018, "tamano"), "Si \"17\" es la tabla, va en `tabla`: enaproce(2018, \"tamano\", tabla = \"17\").")
  )
  expect_match(error(2018, "tamano", 54.1), "Si \"54.1\" es la tabla, va en `tabla`", fixed = TRUE)
})

test_that("enaproce() reconoce el n\u00famero de una tabla escrito de varias formas", {
  escritas <- c("54.1", "54_1", " 54.1 ", "Cuadro 54.1", "tabla 54.1", "HOJA  54.1")
  expect_identical(enaproce_clave_tabla(escritas), rep("54.1", 6))
  expect_identical(enaproce_clave_tabla(54.1), "54.1")
  expect_identical(enaproce_clave_tabla(17), "17")
  expect_identical(enaproce_clave_tabla(c("11A", "\u00cdndice")), c("11a", "indice"))
})

test_that("enaproce() explica por qu\u00e9 no est\u00e1 una tabla", {
  indice <- paste(
    "La base \"micro\" de 2018 tiene 72 tablas: enaproce(2018, \"micro\", tabla = \"indice\") da la clave y el",
    "contenido de cada una."
  )
  expect_identical(
    error(2018, "micro", tabla = "999"), paste("`tabla = \"999\"` no est\u00e1 en la base \"micro\" de 2018.", indice)
  )
  # De otra base o de otra edición
  expect_identical(error(2018, "micro", tabla = "4.1"), paste(
    "`tabla = \"4.1\"` no est\u00e1 en la base \"micro\" de 2018, pero s\u00ed en \"tamano\", \"sector\", \"grandes\" y",
    "\"entidad\".", indice
  ))
  expect_match(
    error(2015, "tamano", tabla = "54.1"),
    "no est\u00e1 en la base \"tamano\" de 2015, sino en la de 2018: los n\u00fameros cambian de una edici\u00f3n a otra. La base",
    fixed = TRUE
  )
  # La clave de una variable, el diccionario o una entidad
  expect_identical(error(2018, "tamano", tabla = "d_54_1"), paste(
    "`tabla = \"d_54_1\"` es una variable de la tabla \"54.1\". Pide esa tabla y elige las filas donde `VARIABLE` es",
    "\"D_54_1\"."
  ))
  expect_match(error(2018, "tamano", tabla = "C_999"), "`tabla = \"C_999\"` no est\u00e1 en la base", fixed = TRUE)
  expect_identical(
    error(2018, "micro", tabla = "diccionario"),
    paste("La ENAPROCE no necesita diccionario: cada fila trae la descripci\u00f3n de su cifra.", indice)
  )
  expect_identical(
    error(2018, "micro", tabla = c("1", "Jalisco")),
    paste("`tabla = \"Jalisco\"` no es una tabla. Si es la entidad, va en `estado`.", indice)
  )
  expect_identical(error(2018, "micro", tabla = c("1", "indice")), "`tabla = \"indice\"` se pide sola, sin otras tablas.")
})

test_that("enaproce() valida la entidad y reconoce una tabla en su lugar", {
  expect_match(error(2018, "entidad", "Jalizco", "1"), "\u00bfQuisiste decir \"Jalisco\"?", fixed = TRUE)
  # También en las bases que no traen entidades
  expect_match(error(2018, "tamano", "Jalizco", "1"), "\u00bfQuisiste decir \"Jalisco\"?", fixed = TRUE)
  expect_identical(
    error(2018, "entidad", "4.1", "1"), "`estado = \"4.1\"` no es una entidad. Si es la tabla, va en `tabla`."
  )
  bases <- enaproce_ediciones()
  entidad <- bases[bases$year == 2018 & bases$base == "entidad", ]
  todas <- sprintf("%02d", 1:32)
  expect_identical(enaproce_validar_estado(NULL, entidad), todas)
  expect_identical(enaproce_validar_estado("nacional", entidad), todas)
  expect_identical(enaproce_validar_estado(c("Colima", 1), entidad), c("06", "01"))
  expect_null(enaproce_validar_estado(NULL, bases[1, ]))
  expect_null(enaproce_validar_estado("nacional", bases[1, ]))
  expect_identical(enaproce_validar_estado("Colima", bases[1, ]), "06")
})

test_that("enaproce() no descarga nada si un argumento no es v\u00e1lido", {
  servidor <- enaproce_local()
  expect_error(enaproce(2017, "tamano", tabla = "1"))
  expect_error(enaproce(2018))
  expect_error(enaproce(2018, "tamano"))
  expect_error(enaproce(2018, "tamano", tabla = "zzz"))
  expect_error(enaproce(2018, "entidad", "Jalizco", "1"))
  # Tampoco si falta el paquete que lee los libros
  local_mocked_bindings(requiere_paquete = function(paquete) detener("Falta ", paquete))
  expect_error(enaproce(2018, "tamano", tabla = "1"), "Falta readxl")
  # El índice no lo necesita
  expect_identical(nrow(enaproce(2018, "tamano", tabla = "indice")), 96L)
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

# Indice -----------------------------------------------------------------------------

test_that("`tabla = \"indice\"` lista las tablas de una base, sin descargar nada", {
  servidor <- enaproce_local()
  expect_silent(indice <- enaproce(2018, "tamano", tabla = "indice"))
  expect_identical(names(indice), c("TABLA", "CONTENIDO", "TEMA", "ANIO"))
  expect_identical(nrow(indice), 96L)
  expect_identical(unlist(indice[indice$TABLA == "53", ], use.names = FALSE), c(
    "53", paste(
      "N\u00famero de empresas seg\u00fan el acceso a las fuentes de financiamiento, as\u00ed como el monto recibido",
      "(millones de pesos)"
    ), "Apoyos gubernamentales y fuentes de financiamiento", "2016-2017"
  ))
  # Las microempresas tienen sus propias tablas, y las demás bases, las mismas
  expect_identical(enaproce(2018, "micro", tabla = "indice")$TABLA[1:2], c("1", "2"))
  expect_true("11a" %in% enaproce(2018, "micro", tabla = "indice")$TABLA)
  expect_identical(enaproce(2018, "entidad", "Colima", "\u00cdndice"), indice)
  expect_identical(nrow(enaproce(2015, "sector", tabla = "indice")), 81L)
  expect_identical(descargas_sig(servidor)$solicitudes, 0)
})

# Tablas de todo el pais ---------------------------------------------------------------

test_that("enaproce() devuelve una fila por cifra, con su precisi\u00f3n", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  leida <- con_mensajes(enaproce(2018, "tamano", tabla = "17"))
  expect_identical(leida$mensajes, c(
    "Descargando las empresas por tama\u00f1o de la ENAPROCE de 2018 (557 KB) ...", sprintf(aviso_forma, "17")
  ))
  datos <- leida$datos
  expect_identical(class(datos), "data.frame")
  expect_identical(names(datos), c("TAMANO", "VARIABLE", "DESCRIPCION", "ANIO", "VALOR", precision_columnas()))
  expect_true(all(vapply(datos[1:4], is.character, logical(1))))
  expect_true(all(vapply(datos[5:8], is.double, logical(1))))
  expect_identical(datos$TAMANO, rep(c("Total", "PyMES", "Micro"), 2))
  expect_identical(datos$VARIABLE, rep(c("C_17", "D_17"), each = 3))
  expect_identical(datos$ANIO, rep(c("2016", "2017"), each = 3))
  expect_identical(datos$VALOR, c(160000, 15000, 145000, 170000, 16000, 154000))
  expect_equal(datos$LIMITE_DE_CONFIANZA_INFERIOR[1], 160000 * (1 - 1.96 * 0.07))
  expect_equal(datos$LIMITE_DE_CONFIANZA_SUPERIOR[1], 160000 * (1 + 1.96 * 0.07))
  expect_identical(datos$COEFICIENTE_DE_VARIACION, rep(c(7, 1.5, 7.5), 2))
  # El encabezado solo dice el año
  expect_identical(
    unique(datos$DESCRIPCION),
    "N\u00famero de empresas que impartieron capacitaci\u00f3n al personal usando capacitadores internos o externos"
  )
  expect_match(attr(datos, "fuente"), "/contenidos/programas/enaproce/2018/tabulados/tam_sema_ENAPROCE18[.]xlsx$")
  expect_null(attr(datos, "nota"))
  # La hoja de una tabla con punto lo lleva en el nombre
  plazo <- callada(2018, "tamano", tabla = 54.1)
  expect_identical(unique(plazo$VARIABLE), c("C_54_1", "D_54_1"))
  expect_identical(unique(plazo$ANIO), "2017")
})

test_that("cada base dice de qu\u00e9 empresas son sus cifras", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  renglones <- function(year, base) {
    datos <- callada(year, base, tabla = "1")
    stats::setNames(list(datos[[1]]), names(datos)[1])
  }
  expect_identical(renglones(2015, "micro"), list(REGION = c("Total", "Norte", "Centro-Occidente", "Centro", "Sur-Sureste")))
  expect_identical(renglones(2015, "tamano"), list(TAMANO = c("Total", "Mediana", "Peque\u00f1a", "Micro")))
  expect_identical(renglones(2015, "sector"), list(SECTOR = c("Total", "Manufacturas", "Comercio", "Servicios")))
  expect_identical(renglones(2015, "grandes"), list(TAMANO = "Grande"))
  expect_identical(renglones(2018, "micro"), list(TAMANO = "Micro"))
  expect_identical(renglones(2018, "tamano"), list(TAMANO = c("Total", "PyMES", "Micro")))
  expect_identical(renglones(2018, "sector"), list(SECTOR = c("Total", "Manufacturas", "Comercio", "Servicios")))
  expect_identical(renglones(2018, "grandes"), list(TAMANO = "Grande"))
})

test_that("la descripci\u00f3n junta los encabezados, y el a\u00f1o va aparte", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  datos <- callada(2018, "tamano", tabla = "53")
  una <- datos[datos$TAMANO == "Total", ]
  titulo <- paste(
    "N\u00famero de empresas seg\u00fan el acceso a las fuentes de financiamiento, as\u00ed como el monto recibido (millones de",
    "pesos)_"
  )
  # Cada año tiene las mismas variables, en otras columnas
  expect_identical(una$VARIABLE, paste0(LETTERS[3:8], "_53"))
  expect_identical(una$ANIO, rep(c("2016", "2017"), each = 3))
  expect_identical(una$DESCRIPCION, rep(paste0(
    titulo, c("Total de empresas", "Recursos propios y utilidades reinvertidas", "Banca comercial")
  ), 2))
  # Las notas que llevaban una letra dicen a qué se refieren
  expect_identical(attr(datos, "nota"), c(
    "Recursos propios: Due\u00f1os, herencia, familia y amigos.", "Banca comercial: Ejemplo de banco, etc\u00e9tera."
  ))
  # Tres niveles, y un dato que no aplica
  personal <- callada(2018, "tamano", tabla = "13")
  expect_identical(unique(sub("^.*funci\u00f3n_", "", personal$DESCRIPCION)), c(
    "Total_Directivos y de supervisi\u00f3n", "Mujeres_Directivos y de supervisi\u00f3n"
  ))
  expect_identical(unique(personal$VARIABLE[personal$ANIO == "2016"]), c("C_13", "D_13"))
  micro <- personal[personal$TAMANO == "Micro", ]
  expect_true(all(is.na(micro[c("VALOR", precision_columnas())])))
  expect_identical(personal$VALOR[1:3], c(5000, 5000, NA))
})

test_that("las marcas de una nota no quedan en la descripci\u00f3n", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  # Con una letra, en medio del encabezado
  datos <- callada(2018, "micro", tabla = "26")
  expect_identical(sub("^.*negocio_", "", datos$DESCRIPCION), c(
    "Total", "Visit\u00f3 a un competidor para ver qu\u00e9 productos est\u00e1n disponibles",
    "Hizo alguna promoci\u00f3n en las redes sociales y en internet", "Ninguna de las anteriores"
  ))
  expect_identical(attr(datos, "nota"), c("Productos: Bienes o servicios.", "Redes sociales: Facebook, twitter."))
  # Un dato reservado
  expect_identical(is.na(datos$VALOR), c(FALSE, FALSE, FALSE, TRUE))
  # Con un número, al final
  datos <- callada(2015, "tamano", tabla = "14")
  expect_identical(unique(sub("^.*[)]_", "", datos$DESCRIPCION)), c(
    "Remuneraci\u00f3n promedio mensual de personal dependiente", "Remuneraci\u00f3n promedio mensual de personal directivo"
  ))
  expect_identical(attr(datos, "nota"), c(
    "Remuneraci\u00f3n promedio mensual de personal dependiente: C\u00e1lculo con el total del personal dependiente",
    "Remuneraci\u00f3n promedio mensual de personal directivo: C\u00e1lculo con el personal directivo"
  ))
  # Una nota sin marca
  expect_identical(attr(callada(2018, "grandes", tabla = "1"), "nota"), "Muestra de una nota de las empresas grandes.")
})

test_that("enaproce() dice lo que hay que saber de cada base", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  grandes <- con_mensajes(enaproce(2018, "grandes", tabla = "15"))
  expect_identical(grandes$mensajes[-(1:2)], c(
    "La muestra de empresas grandes de 2018 no es representativa: el INEGI la incluy\u00f3 solo con fines descriptivos.",
    paste(
      "En la tabla \"15\", la misma clave puede ser otra variable en las bases \"tamano\" y \"sector\": compara las",
      "descripciones antes de unirlas."
    )
  ))
  # La misma clave, con otra variable
  tamano <- callada(2018, "tamano", tabla = "15")
  expect_identical(unique(tamano$ANIO[tamano$VARIABLE == "D_15"]), "2017")
  expect_identical(grandes$datos$ANIO[grandes$datos$VARIABLE == "D_15"], "2016")
  # En 2015 no hay claves
  de_2015 <- con_mensajes(enaproce(2015, "grandes", tabla = "1"))
  expect_identical(de_2015$mensajes, c(
    "Descargando las empresas grandes de la ENAPROCE de 2015 (268 KB) ...", sprintf(aviso_forma, "1"), aviso_claves,
    paste(
      "La muestra de empresas grandes de 2015 es solo indicativa, seg\u00fan el INEGI: no eran parte central del objetivo",
      "de la encuesta."
    )
  ))
  # Una entidad no cambia lo que devuelven las bases de todo el país
  jalisco <- con_mensajes(enaproce(2018, "tamano", "Jalisco", "1"))
  expect_identical(jalisco$mensajes[3], paste(
    "La base \"tamano\" solo trae datos de todo el pa\u00eds: se devuelve completa. Las cifras por entidad est\u00e1n en",
    "`base = \"entidad\"`."
  ))
  completa <- con_mensajes(enaproce(2018, "tamano", "nacional", "1"))
  expect_identical(completa$datos, jalisco$datos)
  expect_identical(completa$mensajes, c(
    "Usando la copia local de las empresas por tama\u00f1o de la ENAPROCE de 2018.", sprintf(aviso_forma, "1")
  ))
})

# Precision de las cifras ----------------------------------------------------------------

test_that("enaproce() avisa cu\u00e1ntas cifras tienen precisi\u00f3n baja", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  leida <- con_mensajes(enaproce(2015, "micro", tabla = "38"))
  # La cifra en 0 no lleva indicadores
  expect_identical(leida$mensajes[4], paste(
    "Precisi\u00f3n baja en 2 de 9 cifras de la tabla \"38\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s): el INEGI pide",
    "usarlas con cautela."
  ))
  datos <- leida$datos
  expect_identical(datos$VALOR[8], 0)
  expect_identical(which(is.na(datos$COEFICIENTE_DE_VARIACION)), 8L)
  expect_identical(datos$COEFICIENTE_DE_VARIACION[9:10], c(30, 41))
  # Sin ninguna, no lo dice
  expect_false(any(grepl("Precisi\u00f3n baja", con_mensajes(enaproce(2015, "micro", tabla = "1"))$mensajes)))
})

test_that("los l\u00edmites en otra unidad pasan a la de la cifra", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  leida <- con_mensajes(enaproce(2015, "micro", tabla = "15"))
  expect_true(paste(
    "En la tabla \"15\", los l\u00edmites de confianza de `D_15` y `F_15` vienen en otra unidad: enaproce() los pasa a la de",
    "la cifra."
  ) %in% leida$mensajes)
  datos <- leida$datos
  expect_false(anyNA(datos))
  mitad <- 1.96 * datos$COEFICIENTE_DE_VARIACION * datos$VALOR / 100
  # Los que eran un millón de veces menores llegan con menos decimales
  expect_equal(datos$LIMITE_DE_CONFIANZA_INFERIOR, datos$VALOR - mitad, tolerance = 1e-4)
  expect_equal(datos$LIMITE_DE_CONFIANZA_SUPERIOR, datos$VALOR + mitad, tolerance = 1e-4)
})

test_that("los indicadores que no son de la cifra quedan en NA", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  leida <- con_mensajes(enaproce(2015, "micro", tabla = "16"))
  expect_true(paste(
    "En 4 filas de la tabla \"16\", los indicadores de precisi\u00f3n que publica el INEGI no corresponden a la cifra: quedan",
    "en NA."
  ) %in% leida$mensajes)
  datos <- leida$datos
  una <- datos[datos$VARIABLE == "C_16", ]
  expect_false(anyNA(una$VALOR))
  # En una fila son iguales a los de la otra estimación
  expect_identical(una$COEFICIENTE_DE_VARIACION, c(NA, 14, NA, NA, NA))
  # Los de la otra variable son los suyos, y el "*" es un dato reservado
  otra <- datos[datos$VARIABLE == "D_16", ]
  expect_identical(otra$VALOR, c(900, NA, 400, NA, 300))
  expect_identical(otra$COEFICIENTE_DE_VARIACION, c(22, NA, 31, NA, 29))
})

# Entidades ------------------------------------------------------------------------------

test_that("enaproce() lee solo los libros de las entidades pedidas", {
  testthat::skip_if_not_installed("readxl")
  servidor <- enaproce_local()
  leida <- con_mensajes(enaproce(2018, "entidad", c("Hidalgo", "Chihuahua"), "17"))
  expect_match(leida$mensajes[1], "^Descargando Hidalgo y Chihuahua de la ENAPROCE de 2018 \\([0-9]+ KB\\) [.]{3}$")
  expect_identical(leida$mensajes[-1], c(sprintf(aviso_forma, "17"), aviso_sectores, paste(
    "Precisi\u00f3n baja en 6 de 20 cifras de la tabla \"17\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s): el INEGI pide",
    "usarlas con cautela."
  )))
  datos <- leida$datos
  expect_identical(names(datos), c(
    "ID_ENTIDAD", "NOMBRE_ENTIDAD", "ID_SECTOR", "NOMBRE_SECTOR", "VARIABLE", "DESCRIPCION", "ANIO", "VALOR",
    precision_columnas()
  ))
  # En el orden en que se piden, con los sectores de cada una
  expect_identical(unique(datos$ID_ENTIDAD), c("13", "08"))
  expect_identical(unique(datos$NOMBRE_ENTIDAD), c("Hidalgo", "Chihuahua"))
  expect_identical(datos$ID_SECTOR[datos$ID_ENTIDAD == "13" & datos$VARIABLE == "C_17"], c("01", "06", "07", "RE"))
  expect_identical(datos$NOMBRE_SECTOR[1:4], c(
    "Alimentos, bebidas, tabaco y confiter\u00eda", "Industria textil", "Productos para la construcci\u00f3n", "Otros"
  ))
  expect_identical(attr(datos, "row.names"), seq_len(20L))
  expect_match(attr(datos, "fuente"), "/2018/tabulados/ENAPROCE_2018_Sect_Estrategicos_IPES[.]zip$")
  # Se descarga el índice del zip y el tramo de cada libro
  pedido <- descargas_sig(servidor)
  expect_identical(pedido$solicitudes, 3)
  expect_lt(pedido$bytes, file.size(muestra("enaproce/ENAPROCE_2018_Sect_Estrategicos_IPES.zip")) * 0.85)
  expect_setequal(
    list.files(file.path(tempdir(), "importinegi", "enaproce")), c("enaproce_2018_08.xlsx", "enaproce_2018_13.xlsx")
  )
  # Otra tabla de las mismas no descarga nada, y una entidad más, solo su libro
  otra <- con_mensajes(enaproce(2018, "entidad", c("Chihuahua", "Hidalgo"), "1"))
  expect_identical(otra$mensajes[1], "Usando la copia local de Chihuahua e Hidalgo de la ENAPROCE de 2018.")
  expect_identical(descargas_sig(servidor)$solicitudes, 3)
  tres <- con_mensajes(enaproce(2018, "entidad", c("cdmx", "Chihuahua", 13), "1"))
  expect_match(tres$mensajes[1], "^Descargando Ciudad de M\u00e9xico de la ENAPROCE de 2018 \\([0-9]+ KB\\) [.]{3}$")
  expect_identical(descargas_sig(servidor)$solicitudes, 4)
  expect_identical(unique(tres$datos$ID_ENTIDAD), c("09", "08", "13"))
})

test_that("enaproce() reconoce a la Ciudad de M\u00e9xico con su nombre de 2015", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  datos <- callada(2015, "entidad", "Ciudad de M\u00e9xico", "1")
  expect_identical(unique(datos$NOMBRE_ENTIDAD), "Ciudad de M\u00e9xico")
  expect_identical(datos$ID_SECTOR, c("08", "09", "RE"))
})

test_that("un t\u00edtulo repetido no se toma por otra variable", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  # En el libro de Chiapas, "Estimación total" está también donde van los límites
  datos <- callada(2015, "entidad", "Chiapas", "2")
  expect_identical(datos$VARIABLE, rep("C_2", 3))
  expect_identical(datos$VALOR, c(700.5, 150.25, 1100.75))
  expect_equal(datos$LIMITE_DE_CONFIANZA_SUPERIOR[1], 700.5 * (1 + 1.96 * 0.14))
})

test_that("enaproce() pone las cifras del otro archivo donde el INEGI publica las de otra tabla", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  leida <- con_mensajes(enaproce(2015, "entidad", "Chihuahua", "12"))
  expect_identical(leida$mensajes[5], paste(
    "En la tabla \"12\" de Chihuahua, el archivo con la precisi\u00f3n trae en `C_12`, `D_12` y `E_12` las remuneraciones de",
    "la tabla \"14\". enaproce() pone las cifras del otro archivo del INEGI, que no trae la precisi\u00f3n: esos indicadores",
    "quedan en NA."
  ))
  datos <- leida$datos
  expect_identical(nrow(datos), 30L)
  expect_identical(datos$VALOR[c(1, 11, 21)], c(5354.6206, 33656.1893, 2058.4858))
  expect_true(all(is.na(datos[precision_columnas()])))
  # Las demás tablas del libro no cambian
  expect_length(con_mensajes(enaproce(2015, "entidad", "Chihuahua", "1"))$mensajes, 4)

  # Si el INEGI corrige el libro, la función ya no lo toca ni lo dice
  bien <- enaproce_corregir(datos, 2015L, "12")
  expect_identical(bien$datos, datos)
  expect_identical(nrow(bien$corregidas), 0L)
  # Solo se corrige la edición y la tabla que son
  publicado <- datos
  lista <- registro_tabla("enaproce_correcciones")
  publicado$VALOR <- as.numeric(lista$publicado[match(
    paste(datos$ID_SECTOR, datos$VARIABLE), paste(lista$sector, lista$variable)
  )])
  expect_identical(nrow(enaproce_corregir(publicado, 2015L, "12")$corregidas), 30L)
  expect_identical(nrow(enaproce_corregir(publicado, 2018L, "12")$corregidas), 0L)
  expect_identical(enaproce_corregir(publicado, 2015L, "14")$datos, publicado)
})

test_that("sin `estado`, la base \"entidad\" trae las 32", {
  bases <- enaproce_ediciones()
  fila <- bases[bases$year == 2015 & bases$base == "entidad", ]
  expect_identical(enaproce_que(fila, sprintf("%02d", 1:32)), "las 32 entidades de la ENAPROCE de 2015")
  expect_identical(enaproce_que(fila, sprintf("%02d", 1:7)), "las 7 entidades de la ENAPROCE de 2015")
  expect_match(enaproce_que(fila, sprintf("%02d", 1:6)), "^Aguascalientes, Baja California, .* y Colima de la")
})

# Varias tablas ---------------------------------------------------------------------------

test_that("enaproce() devuelve varias tablas en una lista", {
  testthat::skip_if_not_installed("readxl")
  servidor <- enaproce_local()
  varias <- con_mensajes(enaproce(2018, "sector", tabla = c("53", "1", "Cuadro 53")))
  expect_type(varias$datos, "list")
  expect_identical(names(varias$datos), c("53", "1"))
  expect_identical(varias$mensajes[2:3], c(aviso_varias, paste(
    "Precisi\u00f3n baja en 2 de 8 cifras de la tabla \"53\" (coeficiente de variaci\u00f3n de 30 % o m\u00e1s): el INEGI pide usarlas",
    "con cautela."
  )))
  expect_identical(descargas_sig(servidor)$solicitudes, 1)
  # Las notas van con su tabla, y la dirección, con el resultado
  expect_length(attr(varias$datos[["53"]], "nota"), 1)
  expect_null(attr(varias$datos[["1"]], "nota"))
  expect_match(attr(varias$datos, "fuente"), "sect_sema_ENAPROCE18[.]xlsx$")
  expect_null(attr(varias$datos[["1"]], "fuente"))
  expect_identical(varias$datos[["1"]], callada(2018, "sector", tabla = "1"), ignore_attr = "fuente")
})

# Archivos que cambian -----------------------------------------------------------------------

test_that("un libro con otra forma es un error, y no se conserva", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  carpeta <- file.path(tempdir(), "importinegi", "enaproce")
  reporte <- paste(
    "Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en",
    "https://github.com/crenteriam/importinegi/issues"
  )
  # La muestra no trae la hoja de la tabla 2
  expect_identical(
    error(2018, "micro", tabla = "2") |> suppressMessages(),
    paste("No se pudo leer la tabla \"2\" de la base \"micro\" de 2018: el archivo no trae su hoja.", reporte)
  )
  expect_identical(list.files(carpeta), character())
  # El libro de otra entidad
  callada(2018, "entidad", "Hidalgo", "1")
  file.rename(file.path(carpeta, "enaproce_2018_13.xlsx"), file.path(carpeta, "enaproce_2018_08.xlsx"))
  expect_identical(
    suppressMessages(error(2018, "entidad", "Chihuahua", "1")),
    paste(
      "No se pudo leer la tabla \"1\" de la base \"entidad\" de 2018 (Chihuahua): el archivo no es el de esa entidad.",
      reporte
    )
  )
  expect_identical(list.files(carpeta), character())
  expect_identical(nrow(callada(2018, "entidad", "Chihuahua", "1")), 6L)
})

test_that("enaproce() reconoce lo que le puede faltar a una hoja", {
  testthat::skip_if_not_installed("readxl")
  cuadros <- registro_tabla("enaproce_cuadros")
  cuadro <- cuadros[cuadros$year == 2018 & cuadros$grupo == "mipymes" & cuadros$tabla == "17", ]
  hoja <- leer_hoja_xlsx(muestra("enaproce/tam_sema_ENAPROCE18.xlsx"), "17")
  expect_identical(nrow(enaproce_leer(hoja, cuadro)$datos), 6L)
  con <- function(renglon, columna, valor) {
    hoja[renglon, columna] <- valor
    enaproce_leer(hoja, cuadro)
  }
  otro <- cuadros[cuadros$year == 2018 & cuadros$grupo == "mipymes" & cuadros$tabla == "53", ]
  expect_error(enaproce_leer(hoja, otro), "el t\u00edtulo de la hoja no es el de la tabla")
  expect_error(enaproce_leer(hoja[, 1:2], cuadro), "el cuadro no tiene el encabezado esperado")
  expect_error(enaproce_leer(hoja[-(9:10), ], cuadro), "el cuadro no tiene el encabezado esperado")
  expect_error(con(9, 4:8, NA), "el cuadro no tiene los indicadores de precisi\u00f3n esperados|coeficiente")
  expect_error(con(9, c(4, 9), "Otro"), "el cuadro no tiene el coeficiente de variaci\u00f3n")
  expect_error(con(10, 6, NA), "el cuadro no tiene los indicadores de precisi\u00f3n esperados")
  expect_error(con(6, 1, NA), "el cuadro no tiene los encabezados de sus variables")
  expect_error(con(6, 3, NA), "el cuadro no tiene los encabezados de sus variables")
  expect_error(con(11, 3, "x"), "no se reconocen sus renglones")
  expect_error(con(12, 4, "s/d"), "trae un valor que no es un n\u00famero: \"s/d\"", fixed = TRUE)
  leido <- enaproce_leer(hoja, cuadro)
  expect_error(enaproce_poner_entidad(leido, "08"), "el archivo no es el de esa entidad")
  leido$areas <- c(leido$areas, "Chihuahua")
  expect_error(enaproce_poner_entidad(leido, "08"), "trae un sector que no se reconoce: \"Total\"", fixed = TRUE)
  # Otra clasificación de los renglones se llama como dice la hoja
  leido$corte <- "antiguedad de la empresa"
  expect_identical(names(enaproce_poner_corte(leido))[1], "ANTIGUEDAD")
})

test_that("los encabezados combinados valen para las columnas que siguen", {
  niveles <- rbind(c("2016", NA, NA, "2017", NA), c("Total", NA, "Mujeres", "Total", NA), c("a", "b", NA, NA, "b"))
  expect_identical(enaproce_encabezados(niveles, 1:5), rbind(
    c("2016", "2016", "2016", "2017", "2017"), c("Total", "Total", "Mujeres", "Total", "Total"),
    # Un nivel vacío debajo de uno que empieza no toma el texto de la columna anterior
    c("a", "b", NA, NA, "b")
  ))
  expect_identical(enaproce_letra(c(1, 2, 24, 25, 50, 51)), c("C", "D", "Z", "AA", "AZ", "BA"))
  anios <- enaproce_anios(c("2017", "Gasto en innovaci\u00f3n. 2013", "Total", "2013 y 2014", "Capacit\u00f3 en 2016", NA, "12016"))
  expect_identical(anios$texto, c(NA, "Gasto en innovaci\u00f3n", "Total", NA, "Capacit\u00f3 en", NA, "12016"))
  expect_identical(anios$anio, c("2017", "2013", NA, "2013-2014", "2016", NA, NA))
  # Los porcentajes que Excel guarda como número
  expect_identical(enaproce_limpiar(c("0", "1", "De 1 a 25%"))$texto, c("0%", "100%", "De 1 a 25%"))
})

# Descarga ------------------------------------------------------------------------------------

test_that("enaproce() descarga una vez cada libro", {
  testthat::skip_if_not_installed("readxl")
  servidor <- enaproce_local()
  callada(2018, "sector", tabla = "1")
  callada(2018, "sector", tabla = "53")
  expect_identical(descargas_sig(servidor)$solicitudes, 1)
  # Con la copia local, los libros quedan en la carpeta del usuario
  withr::local_options(importinegi.cache = TRUE)
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  callada(2018, "sector", tabla = "1")
  callada(2018, "entidad", "Hidalgo", "1")
  carpeta <- file.path(inegi_cache_dir(), "enaproce")
  expect_setequal(list.files(carpeta), c("sect_sema_ENAPROCE18.xlsx", "enaproce_2018_13.xlsx"))
  antes <- descargas_sig(servidor)$solicitudes
  de_nuevo <- con_mensajes(enaproce(2018, "sector", tabla = "1"))
  expect_identical(de_nuevo$mensajes[1], "Usando la copia local de las empresas por sector de la ENAPROCE de 2018.")
  callada(2018, "entidad", "Hidalgo", "17")
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # Una copia cortada se descarga de nuevo
  for (libro in list.files(carpeta, full.names = TRUE)) {
    writeBin(readBin(libro, "raw", 500), libro)
  }
  expect_identical(callada(2018, "sector", tabla = "1")$VALOR[1], 1200000)
  expect_identical(nrow(callada(2018, "entidad", "Hidalgo", "1")), 4L)
  expect_identical(descargas_sig(servidor)$solicitudes, antes + 2)
})

test_that("sin descargas parciales, enaproce() descarga una vez el zip de las entidades", {
  testthat::skip_if_not_installed("readxl")
  servidor <- enaproce_local()
  atender_rango(servidor, FALSE)
  leida <- con_mensajes(enaproce(2018, "entidad", "Hidalgo", "1"))
  expect_identical(nrow(leida$datos), 4L)
  expect_identical(leida$mensajes[1], paste(
    "El servidor del INEGI no acept\u00f3 la descarga parcial de ENAPROCE_2018_Sect_Estrategicos_IPES.zip: se descarga el",
    "archivo completo (25 MB), que se conserva durante esta sesi\u00f3n de R."
  ))
  expect_false(any(grepl("^Descargando Hidalgo", leida$mensajes)))
  antes <- descargas_sig(servidor)$solicitudes
  # Las demás entidades salen de ese zip
  otra <- con_mensajes(enaproce(2018, "entidad", c("Chihuahua", "cdmx"), "1"))
  expect_identical(otra$mensajes, c(sprintf(aviso_forma, "1"), aviso_sectores))
  expect_identical(unique(otra$datos$ID_ENTIDAD), c("08", "09"))
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("si falta un libro, el error lo dice y no queda nada a medias", {
  testthat::skip_if_not_installed("readxl")
  enaproce_local()
  # El zip de muestra no trae el de Jalisco
  expect_identical(
    suppressMessages(error(2018, "entidad", c("Hidalgo", "Jalisco"), "1")),
    paste(
      "El archivo ENAPROCE_2018_Sect_Estrategicos_IPES.zip no trae el de Jalisco de la ENAPROCE de 2018. Es posible que",
      "el INEGI haya cambiado el archivo; puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  )
  # Un libro que no está en el sitio
  original <- enaproce_ediciones
  local_mocked_bindings(enaproce_ediciones = function() {
    bases <- original()
    bases$url <- sub("sect_sema", "sect_otra", bases$url)
    bases
  })
  expect_error(callada(2018, "sector", tabla = "1"), "sect_otra_ENAPROCE18[.]xlsx")
  expect_identical(list.files(file.path(tempdir(), "importinegi", "enaproce")), character())
})
