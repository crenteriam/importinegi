# Las muestras de fixtures/geol las genera data-raw/muestras_geol.R.

# Mensajes de una llamada a sig_geol(), sin el salto de linea final.
mensajes_geol <- function(...) {
  sub("\n$", "", testthat::capture_messages(sig_geol(...)))
}

# Las siete cartas de las muestras, en el orden de su clave.
cartas_geol <- c("E13-3", "E14-1", "E14-2", "E14-5", "E14-7", "F13-7", "F16-10")

# Deja en el registro solo esas cartas, para pedir "nacional".
solo_muestras_geol <- function(entorno = parent.frame()) {
  cartas <- registro_paquete()$geol_cartas
  local_registro(geol_cartas = cartas[cartas$carta %in% cartas_geol, ], entorno = entorno)
}

# Los dos ultimos mensajes cuando se unen varias cartas.
aviso_union_geol <- function(cartas, orillas = TRUE) {
  c(
    paste0(
      "Se unieron ", cartas, " cartas en una sola capa. `CARTA` dice de cu\u00e1l es cada fila y sustituye a las dos ",
      "columnas con el n\u00famero de rengl\u00f3n",
      if (orillas) ". En el l\u00edmite entre dos cartas, los pol\u00edgonos y las l\u00edneas quedan cortados", "."
    ),
    paste0(
      "Proyecci\u00f3n cartogr\u00e1fica de la capa: C\u00f3nica Conforme de Lambert (en metros), con datum ITRF2008. Equivale ",
      "a EPSG:6372. Cada carta viene en su zona UTM, con datum NAD27: sus coordenadas se transformaron para unirlas, con ",
      "una precisi\u00f3n de unos 12 metros."
    )
  )
}
aviso_zona_geol <- function(zona) {
  paste0(
    "Universal Transversa de Mercator (UTM), zona ", zona, " (en metros), con datum NAD27. Equivale a EPSG:267", zona, "."
  )
}

# Capas y cartas --------------------------------------------------------------------------------

test_that("el registro tiene las 26 capas, por tema, y las 142 cartas", {
  capas <- geol_capas()
  expect_identical(nrow(capas), 26L)
  expect_identical(
    unique(capas$base),
    c(
      "fisiograf\u00eda", "geolog\u00eda", "fen\u00f3menos geol\u00f3gicos", "costa", "petrograf\u00eda", "carta geol\u00f3gica"
    )
  )
  expect_identical(capas$capa[capas$cobertura == "por carta"], c("rocas", "estructuras", "sitios_geologicos"))
  # Todas se escriben sin acentos, sin espacios y en minusculas
  expect_identical(capas$capa, gsub(" ", "_", normalizar_texto(gsub("_", " ", capas$capa))))
  cartas <- geol_cartas()
  expect_identical(nrow(cartas), 142L)
  expect_identical(vapply(cartas$carta, geol_reconocer_carta, "", USE.NAMES = FALSE), cartas$carta)
  # Lo que dice la ayuda
  expect_identical(sum(!is.na(cartas$bytes_estructuras)), 130L)
  expect_identical(sum(!is.na(cartas$bytes_sitios_geologicos)), 135L)
  expect_identical(geol_bytes_carta(cartas, "rocas"), cartas$bytes_rocas)
  expect_identical(
    geol_lista_capas(),
    paste0(
      "Capas de sig_geol(). Fisiograf\u00eda: \"provincias\", \"subprovincias\", \"topoformas\". Geolog\u00eda: \"fallas\", ",
      "\"minas\", \"rocas_nacional\". Fen\u00f3menos geol\u00f3gicos: \"sismos\", \"volcanes\", \"movimientos\", ",
      "\"inundaciones\", \"erosion_costera\", \"subsidencia\", \"sitios_subsidencia\", \"colapsos\", \"zonas_inundacion\". ",
      "Costa: \"playas\", \"tipo_costa\", \"infraestructura_costera\", \"transectos\". Petrograf\u00eda: \"muestras_igneas\", ",
      "\"muestras_sedimentarias\", \"muestras_metamorficas\", \"muestras_fosiles\". Carta geol\u00f3gica, con `carta`: ",
      "\"rocas\", \"estructuras\", \"sitios_geologicos\"."
    )
  )
})

test_that("sig_geol() exige la capa y lista las 26", {
  lista <- geol_lista_capas()
  expect_error(sig_geol(), paste("Debes indicar la capa en `capa`.", lista), fixed = TRUE)
  expect_error(sig_geol(NULL), "Debes indicar la capa en `capa`", fixed = TRUE)
  expect_error(sig_geol(carta = "E14-2"), "Debes indicar la capa en `capa`", fixed = TRUE)
  expect_error(sig_geol("textura"), paste("`capa = \"textura\"` no es una opci\u00f3n v\u00e1lida.", lista), fixed = TRUE)
  expect_error(sig_geol(TRUE), paste("`capa = TRUE` no es una opci\u00f3n v\u00e1lida.", lista), fixed = TRUE)
  expect_error(sig_geol(c("sismos", "minas")), "Falta indicar el argumento `capa`")
  expect_error(sig_geol(NA), "Falta indicar el argumento `capa`")
  expect_error(sig_geol(""), "no es una opci\u00f3n v\u00e1lida")
})

test_that("`capa` no distingue may\u00fasculas, acentos, espacios ni guiones bajos", {
  elegida <- function(capa) geol_capa(capa)$capa
  expect_identical(elegida("SISMOS"), "sismos")
  expect_identical(elegida(" Erosi\u00f3n Costera "), "erosion_costera")
  expect_identical(elegida("Muestras \u00edgneas"), "muestras_igneas")
  expect_identical(elegida("sitios geol\u00f3gicos"), "sitios_geologicos")
  expect_identical(elegida("Rocas nacional"), "rocas_nacional")
  for (capa in geol_capas()$capa) {
    expect_identical(elegida(capa), capa, info = capa)
  }
})

test_that("un a\u00f1o en el lugar de la capa se explica: la funci\u00f3n no lo lleva", {
  inicio <- function(escrito) {
    paste0(
      "`capa = ", escrito, "` no es una capa. sig_geol() no lleva el a\u00f1o, porque cada capa tiene una sola edici\u00f3n: ",
      "basta el nombre, como en "
    )
  }
  # Como en las demas funciones, con el año primero: se sugiere la llamada corregida
  expect_error(sig_geol(2024, "minas"), paste0(inicio("2024"), "sig_geol(\"minas\")."), fixed = TRUE)
  expect_error(sig_geol("2002", "Fallas"), paste0(inicio("\"2002\""), "sig_geol(\"fallas\")."), fixed = TRUE)
  expect_error(sig_geol(2024), paste0(inicio("2024"), "sig_geol(\"sismos\"). ", geol_lista_capas()), fixed = TRUE)
  expect_error(sig_geol(2024, "E14-2"), paste0(inicio("2024"), "sig_geol(\"sismos\"). Capas de"), fixed = TRUE)
})

test_that("una carta o el nombre de un archivo en el lugar de la capa se explican", {
  expect_error(
    sig_geol("e14-2"),
    paste0(
      "`capa = \"e14-2\"` es la clave de una carta: va en `carta`, y en `capa`, la capa. Por ejemplo, ",
      "sig_geol(\"rocas\", carta = \"E14-2\")."
    ),
    fixed = TRUE
  )
  esperado <- "`capa = \"sismo_infg_v3\"` es el nombre del archivo del INEGI. En sig_geol() esa capa se llama \"sismos\"."
  expect_error(sig_geol("sismo_infg_v3"), esperado, fixed = TRUE)
  expect_error(sig_geol("Fallas fracturas"), "esa capa se llama \"fallas\"", fixed = TRUE)
  # Una carta que no existe no se toma por una
  expect_error(sig_geol("A10-1"), "no es una opci\u00f3n v\u00e1lida")
})

test_that("las capas por carta exigen `carta` y dicen c\u00f3mo se escribe", {
  esperado <- function(capa, cartas, tamano) {
    paste0(
      "El INEGI publica la capa \"", capa, "\" por carta: indica cu\u00e1l en `carta`. Se escribe su clave (\"E14-2\"), varias ",
      "(c(\"E14-2\", \"E14-5\")) o \"nacional\", que son las ", cartas, " (", tamano, "). La vi\u00f1eta ",
      "vignette(\"capas-geograficas\") dice cu\u00e1l es la de cada lugar."
    )
  }
  # Las rocas tienen ademas una capa de todo el pais
  expect_error(
    sig_geol("rocas"),
    paste0(
      esperado("rocas", 142, "129 MB"), " Con menos detalle, la capa \"rocas_nacional\" cubre todo el pa\u00eds sin `carta` ",
      "(Geolog\u00eda, escala 1:1 000 000; 28 MB)."
    ),
    fixed = TRUE
  )
  sin_ella <- conditionMessage(expect_error(sig_geol("estructuras", NULL)))
  expect_identical(sin_ella, esperado("estructuras", 130, "19 MB"))
  expect_error(sig_geol("sitios_geologicos", character()), esperado("sitios_geologicos", 135, "1019 KB"), fixed = TRUE)
  expect_error(sig_geol("rocas", NA), "indica cu\u00e1l en `carta`", fixed = TRUE)
  expect_error(sig_geol("rocas", c("E14-2", NA)), "indica cu\u00e1l en `carta`", fixed = TRUE)
  # En las demas, `carta` sobra
  expect_error(
    sig_geol("sismos", carta = "E14-2"),
    paste0(
      "La capa \"sismos\" es de todo el pa\u00eds y se pide sin `carta`: sig_geol(\"sismos\"). El argumento es solo para ",
      "\"rocas\", \"estructuras\", \"sitios_geologicos\"."
    ),
    fixed = TRUE
  )
  expect_error(sig_geol("minas", "nacional"), "se pide sin `carta`: sig_geol(\"minas\")", fixed = TRUE)
})

test_that("la clave de una carta se reconoce escrita de varias maneras", {
  formas <- c("E14-2", "e14-2", " E14 2 ", "E142", "E1402", "e14-02", "E14_2")
  expect_identical(vapply(formas, geol_reconocer_carta, "", USE.NAMES = FALSE), rep("E14-2", 7))
  expect_identical(geol_reconocer_carta("F1610"), "F16-10")
  expect_identical(geol_reconocer_carta("e14-11"), "E14-11")
  for (ajena in list("E14", "14-2", "", NA, NA_character_, 142, NULL, c("E14-2", "E14-5"), "Oaxaca", "E14-123")) {
    expect_identical(geol_reconocer_carta(ajena), NA_character_)
  }
  rocas <- geol_capa("rocas")
  elegidas <- function(carta, capa = rocas) geol_elegir_cartas(carta, capa)$carta
  # En el orden de las claves y sin repetir
  expect_identical(elegidas(c("e1405", "E14-2", "E14 5")), c("E14-2", "E14-5"))
  expect_identical(elegidas(list("F16-10", "D153")), c("D15-3", "F16-10"))
  expect_identical(elegidas("Nacional"), geol_cartas()$carta)
  expect_length(elegidas(c("nacional", "nacional"), geol_capa("estructuras")), 130)
  expect_null(geol_elegir_cartas(NULL, geol_capa("sismos")))
})

test_that("una entidad en `carta` da la llamada con las cartas que la cubren", {
  expect_error(
    sig_geol("rocas", carta = "Tlaxcala"),
    paste0(
      "`carta = \"Tlaxcala\"` es una entidad, y el INEGI publica esta capa por carta. Tlaxcala est\u00e1 en 2 cartas ",
      "(1.4 MB): sig_geol(\"rocas\", carta = c(\"E14-2\", \"E14-3\"))."
    ),
    fixed = TRUE
  )
  # Por su clave o su abreviatura, como en `estado`, y cada capa con sus cartas
  expect_error(
    sig_geol("rocas", carta = 17),
    "`carta = 17` es una entidad.*Morelos est\u00e1 en 2 cartas.*c\\(\"E14-2\", \"E14-5\"\\)"
  )
  expect_error(
    sig_geol("rocas", carta = "CDMX"),
    "Ciudad de M\u00e9xico est\u00e1 en una carta (710 KB): sig_geol(\"rocas\", carta = \"E14-2\").",
    fixed = TRUE
  )
  de_nayarit <- function(capa) conditionMessage(expect_error(sig_geol(capa, "Nayarit")))
  expect_match(de_nayarit("rocas"), "\"F13-7\"", fixed = TRUE)
  expect_no_match(de_nayarit("estructuras"), "\"F13-7\"", fixed = TRUE)
})

test_that("una clave que no existe se explica con las de su hoja", {
  ayuda <- geol_ayuda_cartas("rocas")
  expect_error(
    sig_geol("rocas", "I11-1"),
    paste("`carta = \"I11-1\"` no es la clave de una carta. Las que empiezan con I11 son \"I11-11\", \"I11-12\".", ayuda),
    fixed = TRUE
  )
  expect_error(sig_geol("rocas", "todas"), paste("`carta = \"todas\"` no es la clave de una carta.", ayuda), fixed = TRUE)
  expect_error(sig_geol("rocas", c("E14-2", "E14-20")), "`carta = \"E14-20\"` no es la clave de una carta", fixed = TRUE)
  expect_error(sig_geol("rocas", ""), "`carta = \"\"` no es la clave de una carta", fixed = TRUE)
  expect_error(sig_geol("rocas", 142), "`carta = 142` no es la clave de una carta", fixed = TRUE)
  # "nacional" ya las incluye todas
  expect_error(
    sig_geol("rocas", c("nacional", "E14-2")),
    paste0(
      "`carta = \"nacional\"` ya incluye a todas las cartas y no se combina con otras. Usa `carta = \"nacional\"` para todo el ",
      "pa\u00eds, o indica solo las cartas que necesitas."
    ),
    fixed = TRUE
  )
})

test_that("una carta que no trae la capa se explica", {
  expect_error(
    sig_geol("estructuras", "F13-7"), "La carta F13-7 no trae la capa \"estructuras\", solo \"rocas\".", fixed = TRUE
  )
  expect_error(sig_geol("sitios_geologicos", "F12-5"), "La carta F12-5 no trae la capa .*, solo \"rocas\", \"estructuras\"[.]$")
  expect_error(
    sig_geol("estructuras", c("F13-7", "F13-4", "G11-6")), "Las cartas F13-4, F13-7 y G11-6 no traen la capa \"estructuras\".",
    fixed = TRUE
  )
  # Si alguna la trae, se devuelve y se dice cuales no
  expect_message(
    elegidas <- geol_elegir_cartas(c("F13-7", "E14-2"), geol_capa("estructuras")),
    "La capa \"estructuras\" no est\u00e1 en la carta F13-7: se devuelve la de las dem\u00e1s.", fixed = TRUE
  )
  expect_identical(elegidas$carta, "E14-2")
  # Todo el pais no lleva ese aviso
  expect_silent(geol_elegir_cartas("nacional", geol_capa("estructuras")))
  expect_identical(geol_nombrar_cartas(c("A", "B")), "las cartas A y B")
  expect_identical(geol_nombrar_cartas(cartas_geol[1:3]), "las cartas E13-3, E14-1 y E14-2")
  expect_identical(geol_nombrar_cartas(geol_cartas()$carta[1:11]), "11 cartas")
})

test_that("bases_importinegi() lista los temas con sus capas", {
  bases <- bases_importinegi("sig_geol")
  expect_identical(bases$year, c(1977L, 2001L, 2002L, 2011L, 2019L, 2024L, 2024L))
  expect_identical(
    bases$base,
    c(
      "carta geol\u00f3gica", "fisiograf\u00eda", "geolog\u00eda", "fen\u00f3menos geol\u00f3gicos", "petrograf\u00eda",
      "fen\u00f3menos geol\u00f3gicos", "costa"
    )
  )
  expect_identical(bases$tablas[1], "rocas, estructuras, sitios_geologicos")
  expect_identical(bases$tablas[4], "colapsos, zonas_inundacion")
  expect_identical(bases$descripcion[1], "Carta geol\u00f3gica, escala 1:250 000, serie I, de 1977 a 1989")
  expect_identical(bases$cobertura, c("por carta", rep("nacional", 6)))
  expect_true(all(is.na(bases$modulo)))
  expect_identical(unique(bases$formato), "shp")
  # El peso de las capas, no el de los zip. Con dos decimales si con uno se redondea a cero
  expect_equal(bases$tamano_mb, c(149.2, 34.6, 30.9, 0.03, 1.3, 8.7, 30.3))
  expect_setequal(unlist(strsplit(bases$tablas, ", ")), geol_capas()$capa)
  expect_identical(bases_importinegi("geol"), bases)
  expect_identical(bases_importinegi("sig_geol()", 2011)$tablas, "colapsos, zonas_inundacion")
  # Va entre la Delimitacion de Colonias y el Marco Geoestadistico
  proyectos <- unique(bases_importinegi()$proyecto)
  expect_identical(proyectos[match("sig_dcah", proyectos) + 0:2], c("sig_dcah", "sig_geol", "sig_mg"))
})

# Descarga ------------------------------------------------------------------------------------------

test_that("descarga solo los archivos de la capa pedida", {
  servidor <- geol_local()
  zip <- muestra("geol/producto_794551118276_s.zip")
  partes <- usyv_archivos_capa(zip_indice_local(zip), "sismo_infg_v3")
  expect_setequal(partes$extension, c("shp", "shx", "dbf", "prj", "cpg"))
  antes <- descargas_sig(servidor)
  mensajes <- mensajes_geol("sismos")
  despues <- descargas_sig(servidor)
  # El tamaño es el del registro
  expect_identical(
    mensajes[1],
    "Descargando la capa \"sismos\" (Inventario Nacional de Fen\u00f3menos Geol\u00f3gicos; edici\u00f3n de 2024): 6.8 MB ..."
  )
  expect_lte(despues$solicitudes - antes$solicitudes, 4)
  expect_lt(despues$bytes - antes$bytes, file.size(zip) / 2)
  # Otra capa del mismo producto: el indice ya se tiene
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(sig_geol("volcanes"))
  expect_identical(descargas_sig(servidor)$solicitudes, antes + 1)
})

test_that("una capa guardada en un zip dentro del producto se descarga sin el resto", {
  servidor <- geol_local()
  antes <- descargas_sig(servidor)
  suppressMessages(rocas <- sig_geol("rocas", "E14-2"))
  despues <- descargas_sig(servidor)
  # El final del producto, el encabezado del zip de adentro, su final y los archivos de la capa. Los
  # metadatos, que son la mitad del producto, no se descargan completos
  expect_identical(despues$solicitudes - antes$solicitudes, 4)
  zip <- muestra("geol/producto_702825674595_s.zip")
  expect_identical(zip_indice_local(zip)$nombre[1], "conjunto_de_datos/cdgv_1_250_000_serie1.zip")
  # Otra capa de la misma carta
  suppressMessages(sig_geol("estructuras", "E14-2"))
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes + 1)
  # Si el final del zip de adentro ya vino con el del producto, no se pide otra vez
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(sig_geol("rocas", "E14-5"))
  expect_identical(descargas_sig(servidor)$solicitudes, antes + 3)
  # El nombre del zip de adentro puede no estar en UTF-8
  nombre <- zip_indice_local(muestra("geol/producto_702825267599_s.zip"))$nombre
  expect_true("Subprovincias fisiogr_ficas.zip" %in% nombre)
  expect_identical(nrow(suppressMessages(sig_geol("subprovincias"))), 3L)
  # Y puede no haber un zip adentro
  expect_identical(nrow(suppressMessages(sig_geol("sitios_geologicos", "F16-10"))), 3L)
})

test_that("lo descargado se conserva durante la sesi\u00f3n", {
  servidor <- geol_local()
  primera <- suppressMessages(sig_geol("fallas"))
  rocas <- suppressMessages(sig_geol("rocas", "E14-2"))
  antes <- descargas_sig(servidor)$solicitudes
  expect_identical(
    mensajes_geol("fallas")[1],
    "Usando la copia local de la capa \"fallas\" (Geolog\u00eda, escala 1:1 000 000; edici\u00f3n de 2002)."
  )
  expect_identical(suppressMessages(sig_geol("Fallas")), primera)
  expect_identical(suppressMessages(sig_geol("rocas", "e1402")), rocas)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # Con una carta mas, se descarga solo esa
  carta <- "(Carta geol\u00f3gica, escala 1:250 000, serie I, de 1977 a 1989)"
  expect_identical(
    mensajes_geol("rocas", c("E14-2", "E14-5"))[1:2],
    c(
      paste0("Usando la copia local de la capa \"rocas\" de la carta E14-2 ", carta, "."),
      paste0("Descargando la capa \"rocas\" de la carta E14-5 ", carta, ": 1.4 MB ...")
    )
  )
  # No quedan archivos sueltos en la carpeta temporal
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
  expect_identical(
    list.files(file.path(tempdir(), "importinegi", "geol")),
    c("geol_2002_fallas.zip", "geol_E14-2_rocas.zip", "geol_E14-5_rocas.zip")
  )
})

test_that("con importinegi.cache = TRUE las capas se conservan entre sesiones", {
  servidor <- geol_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  expect_identical(geol_ruta_local("x.zip"), file.path(carpeta, "geol", "x.zip"))
  capa <- suppressMessages(sig_geol("minas"))
  expect_true(es_zip(file.path(carpeta, "geol", "geol_2002_minas.zip")))
  # En otra sesion no hay nada en la memoria, y no hace falta el servidor
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(expect_message(otra <- sig_geol("minas"), "Usando la copia local de la capa \"minas\""))
  expect_identical(otra, capa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # La opcion se revisa antes de descargar
  options(importinegi.cache = "si")
  expect_error(sig_geol("fallas"), "La opci\u00f3n `importinegi.cache` debe ser TRUE o FALSE.", fixed = TRUE)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("un producto incompleto o que ya no se publica se reporta", {
  geol_local()
  capas <- registro_paquete()$geol_capas
  capas$archivo[capas$capa == "fallas"] <- "otro_nombre"
  minas <- capas$capa == "minas"
  capas$ruta[minas] <- sub("[0-9]+_s[.]zip$", "000000000000_s.zip", capas$ruta[minas])
  local_registro(geol_capas = capas)
  expect_error(
    suppressMessages(sig_geol("fallas")),
    paste0(
      "El archivo 702825267605_s.zip no tiene la estructura esperada: no contiene completa la capa \"otro_nombre\". Puedes ",
      "reportarlo en https://github.com/crenteriam/importinegi/issues"
    ),
    fixed = TRUE
  )
  expect_error(suppressMessages(sig_geol("minas")), "El INEGI no tiene publicado el archivo .*000000000000_s[.]zip")
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    partes <- archivos(indice, archivo)
    if (!is.null(partes)) partes[partes$extension != "shx", ]
  })
  expect_error(suppressMessages(sig_geol("rocas", "E14-5")), "no contiene completa la capa \"e1405pg\"")
})

test_that("si falla la descarga de una carta, las anteriores se conservan", {
  servidor <- geol_local()
  error <- function(cartas) conditionMessage(expect_error(suppressMessages(sig_geol("rocas", cartas))))
  # La D15-3 no esta en el servidor, y va antes que la otra: no hay nada que conservar
  primera <- error(c("D15-3", "E14-2"))
  expect_match(primera, "El INEGI no tiene publicado el archivo .*702825674687_s[.]zip")
  expect_false(endsWith(primera, aviso_reintento(1)))
  # La F16-11 va al final
  tercera <- error(c("E14-2", "E14-5", "F16-11"))
  expect_match(tercera, "El INEGI no tiene publicado el archivo .*_s[.]zip")
  expect_true(endsWith(tercera, aviso_reintento(2)))
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(
    mensajes_geol("rocas", c("E14-2", "E14-5"))[1],
    "^Usando la copia local de la capa \"rocas\" de las cartas E14-2 y E14-5 "
  )
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("una copia da\u00f1ada no se conserva", {
  geol_local()
  suppressMessages(sig_geol("rocas", "E14-5"))
  copia <- file.path(tempdir(), "importinegi", "geol", "geol_E14-5_rocas.zip")
  # Se trunca el DBF dentro de la copia: el zip sigue siendo valido, pero su contenido no se
  # puede extraer completo
  fuente <- zip_fuente_local(copia)
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), "capa")
  partes$comprimido[partes$extension == "dbf"] <- partes$comprimido[partes$extension == "dbf"] - 30
  danada <- paste0(copia, ".danada")
  zip_fuente_empacar(fuente, partes, paste0("capa.", partes$extension), danada)
  file.copy(danada, copia, overwrite = TRUE)
  expect_error(
    suppressMessages(sig_geol("rocas", "E14-5")),
    "La capa \"rocas\" de la carta E14-5 lleg\u00f3 incompleta o da\u00f1ada \\(.*\\)[.] Intenta de nuevo[.]"
  )
  expect_false(file.exists(copia))
  # La siguiente llamada la descarga otra vez
  suppressMessages(expect_message(capa <- sig_geol("rocas", "E14-5"), "Descargando la capa \"rocas\""))
  esperar_un_mapa(capa)
  # Una copia cortada tampoco se usa
  writeBin(readBin(copia, "raw", 300), copia)
  suppressMessages(expect_message(sig_geol("rocas", "E14-5"), "Descargando la capa \"rocas\""))
})

test_that("si el servidor no permite descargar una parte, se descarga el producto completo", {
  servidor <- geol_local()
  atender_rango(servidor, FALSE)
  antes <- descargas_sig(servidor)$solicitudes
  mensajes <- mensajes_geol("sismos")
  expect_identical(
    mensajes[2],
    paste0(
      "El servidor del INEGI no acept\u00f3 la descarga parcial de 794551118276_s.zip: se descarga el archivo completo (11 MB), ",
      "que se conserva durante esta sesi\u00f3n de R."
    )
  )
  # Dos solicitudes: la primera se corta al ver que llega el archivo completo
  despues <- descargas_sig(servidor)$solicitudes
  expect_identical(despues - antes, 2)
  completo <- file.path(tempdir(), "importinegi", "geol", "794551118276_s.zip")
  producto <- muestra("geol/producto_794551118276_s.zip")
  expect_identical(unname(tools::md5sum(completo)), unname(tools::md5sum(producto)))
  # Las demas capas salen de esa copia, y el mensaje lo dice
  expect_match(mensajes_geol("volcanes")[1], "^Usando la copia local de la capa \"volcanes\"")
  volcanes <- suppressMessages(sig_geol("volcanes"))
  rocas <- suppressMessages(sig_geol("rocas", c("E14-2", "E14-5")))
  expect_match(
    mensajes_geol("estructuras", c("E14-2", "E14-5"))[1],
    "^Usando la copia local de la capa \"estructuras\" de las cartas"
  )
  # El resultado es el mismo que con la descarga por capa
  atender_rango(servidor, TRUE)
  unlink(file.path(tempdir(), "importinegi", "geol"), recursive = TRUE)
  memoria_borrar()
  expect_identical(suppressMessages(sig_geol("volcanes")), volcanes)
  expect_identical(suppressMessages(sig_geol("rocas", c("E14-2", "E14-5"))), rocas)
  expect_false(file.exists(completo))
})

test_that("avisa si la descarga pasa de 50 MB, que solo pasa con las rocas de muchas cartas", {
  geol_local()
  cartas <- geol_cartas()
  rocas <- geol_capa("rocas")
  esperado <- paste0(
    "Descargando la capa \"rocas\" de 142 cartas (Carta geol\u00f3gica, escala 1:250 000, serie I, de 1977 a 1989): 129 MB. ",
    "Son muchos archivos y puede tardar varios minutos ...\n"
  )
  expect_identical(testthat::capture_messages(geol_avisar_descarga(rocas, cartas, rep(FALSE, 142))), esperado)
  otras <- testthat::capture_messages(geol_avisar_descarga(geol_capa("estructuras"), cartas[1:4, ], rep(FALSE, 4)))
  expect_no_match(otras, "varios minutos")
  # Las capas de todo el pais pesan 28 MB o menos, como dice la ayuda
  capas <- geol_capas()
  expect_identical(tamano_texto(max(capas$bytes_capa[capas$cobertura == "nacional"])), "28 MB")
})

# Contenido ---------------------------------------------------------------------------------------------

test_that("cada capa de todo el pa\u00eds es un objeto sf con sus columnas en may\u00fasculas y su proyecci\u00f3n", {
  geol_local()
  capas <- geol_capas()
  capas <- capas[capas$cobertura == "nacional", ]
  tipos <- c(
    provincias = "POLYGON", subprovincias = "POLYGON", topoformas = "POLYGON", fallas = "LINESTRING",
    rocas_nacional = "POLYGON", subsidencia = "LINESTRING", zonas_inundacion = "POLYGON", playas = "LINESTRING",
    tipo_costa = "LINESTRING", infraestructura_costera = "POLYGON"
  )
  lambert <- "Proyecci\u00f3n cartogr\u00e1fica de la capa: C\u00f3nica Conforme de Lambert (en metros), con datum "
  avisos <- c(
    paste0(lambert, "ITRF92. Equivale a EPSG:6362."), paste0(lambert, "ITRF2008. Equivale a EPSG:6372."),
    paste0(
      "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, en ",
      "grados), con datum ITRF2008. Equivale a EPSG:6365."
    )
  )
  for (i in seq_len(nrow(capas))) {
    nombre <- capas$capa[i]
    mensajes <- testthat::capture_messages(capa <- sig_geol(nombre))
    esperar_un_mapa(capa)
    expect_gt(nrow(capa), 0, label = nombre)
    expect_identical(names(capa), toupper(names(capa)), info = nombre)
    expect_identical(names(capa)[ncol(capa)], "GEOMETRY", info = nombre)
    expect_identical(names(attr(capa, "agr")), setdiff(names(capa), "GEOMETRY"), info = nombre)
    expect_identical(attr(capa, "fuente"), inegi_url(capas$ruta[i]), info = nombre)
    expect_null(attr(capa, "declarada"))
    tipo <- if (nombre %in% names(tipos)) tipos[[nombre]] else "POINT"
    expect_identical(as.character(unique(sf::st_geometry_type(capa))), tipo, info = nombre)
    # El ultimo mensaje es el de la proyeccion, como dice la ayuda
    aviso <- if (capas$base[i] == "petrograf\u00eda") 3 else if (capas$edicion[i] == 2024) 2 else 1
    expect_identical(sub("\n$", "", mensajes[length(mensajes)]), avisos[aviso], info = nombre)
    texto <- sf::st_drop_geometry(capa)
    texto <- unlist(texto[vapply(texto, is.character, logical(1))])
    expect_true(all(validUTF8(texto[!is.na(texto)])), info = nombre)
    expect_false(any(toupper(texto) %in% c("NULL", "N/A", "NO APLICA", "NO APLICABLE")), info = nombre)
  }
  # Los avisos son mensajes: se pueden omitir
  expect_silent(suppressMessages(sig_geol("sismos")))
})

test_that("el texto se lee con la codificaci\u00f3n de cada archivo, aunque no la declare", {
  geol_local()
  leer <- function(...) suppressMessages(sig_geol(...))
  # Latin-1, UTF-8 y UTF-8 sin declarar
  expect_identical(leer("provincias")$NOMBRE, c(NA, "SIERRA MADRE ORIENTAL", "EJE NEOVOLC\u00c1NICO", NA))
  expect_identical(leer("volcanes")$NOMBRE[2], "Paricut\u00edn")
  expect_identical(leer("movimientos")$TIPO[3], "Ca\u00eddo")
  expect_identical(leer("transectos")$LATITUD[1], "32\u00b0 22' 31.100\"")
  # Un nombre de columna con acento
  expect_true("L\u00c1MINA" %in% names(leer("muestras_igneas")))
  # "N/D" y "N" se conservan, como dice la ayuda
  expect_identical(leer("colapsos")$AFECTACION, c("Infraestructura urbana", "N", "N/D"))
})

test_that("los ejemplos de la ayuda eligen lo que dicen", {
  geol_local()
  leer <- function(...) suppressMessages(sig_geol(...))
  provincias <- leer("provincias")
  provincias <- provincias[provincias$ENTIDAD == "PROVINCIA", ]
  expect_identical(provincias$NOMBRE, c("SIERRA MADRE ORIENTAL", "EJE NEOVOLC\u00c1NICO"))
  # "N/D" no es un numero: la comparacion es NA, y no cuenta como un sismo fuerte
  sismos <- leer("sismos")
  expect_warning(fuertes <- sismos[as.numeric(sismos$MAGNITUD) >= 7, ], "NAs introduced|NAs introducidos")
  expect_identical(sum(!is.na(fuertes$MAGNITUD)), 1L)
  minas <- leer("minas")
  datos <- c("X_COORD", "Y_COORD", "ENTIDAD", "TIPO", "P_MINERAL", "S_MINERAL", "T_MINERAL")
  minas <- minas[!duplicated(sf::st_drop_geometry(minas)[datos]), ]
  expect_identical(minas$OBJECTID, c(1L, 3L, 5L, 6L, 7L))
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_no_error(plot(provincias["NOMBRE"]))
  expect_no_error(plot(leer("rocas", "E14-2")["CLASE"]))
})

# Cartas ---------------------------------------------------------------------------------------------------

test_that("una carta se devuelve como la publica el INEGI, con su proyecci\u00f3n asignada", {
  geol_local()
  mensajes <- mensajes_geol("rocas", "E14-2")
  expect_identical(
    mensajes,
    c(
      paste0(
        "Descargando la capa \"rocas\" de la carta E14-2 (Carta geol\u00f3gica, escala 1:250 000, serie I, de 1977 a 1989): ",
        "710 KB ..."
      ),
      paste0(
        "El archivo no declara su proyecci\u00f3n cartogr\u00e1fica: se asign\u00f3 la que indican los metadatos del INEGI, ",
        aviso_zona_geol(14)
      )
    )
  )
  rocas <- suppressMessages(sig_geol("rocas", "E14-2"))
  esperar_un_mapa(rocas)
  expect_identical(
    names(rocas),
    c(
      "AREA", "PERIMETER", "E1402PG_", "E1402PG_ID", "CLAVE", "FC", "ENTIDAD", "CLASE", "TIPO", "ERA", "DIV_ERA", "SISTEMA",
      "UNION_SIST", "SERIE", "UNION_SER", "GEOMETRY"
    )
  )
  expect_identical(sf::st_crs(rocas), sf::st_crs(26714))
  expect_null(attr(rocas, "declarada"))
  expect_match(attr(rocas, "fuente"), "/Geologia_hist/1_250_000/702825674595_s[.]zip$")
  # La superficie de cada poligono, con su hueco, es la que trae la tabla
  expect_equal(as.numeric(sf::st_area(rocas)), rocas$AREA, tolerance = 1e-9)
  expect_identical(lengths(lapply(sf::st_geometry(rocas), unclass)), c(1L, 2L, 1L))
  expect_identical(rocas$CLASE, c("\u00cdgnea extrusiva", NA, NA))
  sitios <- suppressMessages(sig_geol("sitios_geologicos", "E14-2"))
  expect_equal(unname(sf::st_coordinates(sitios)), cbind(sitios$X_COORD, sitios$Y_COORD), tolerance = 1e-9)
  expect_true("E1402PTG_I" %in% names(sitios))
  # Cada carta, en la zona de su hoja
  expect_identical(sf::st_crs(suppressMessages(sig_geol("rocas", "E13-3"))), sf::st_crs(26713))
  expect_identical(sf::st_crs(suppressMessages(sig_geol("rocas", "F16-10"))), sf::st_crs(26716))
})

test_that("si una carta declara otra proyecci\u00f3n, se usa la de los metadatos y se avisa", {
  geol_local()
  mensajes <- mensajes_geol("rocas", "E14-7")
  expect_identical(
    mensajes[2],
    paste0(
      "El archivo declara el datum ITRF92, que no corresponde a sus coordenadas: se asign\u00f3 la proyecci\u00f3n que ",
      "indican los metadatos del INEGI, ", aviso_zona_geol(14)
    )
  )
  rocas <- suppressMessages(sig_geol("rocas", "E14-7"))
  expect_identical(sf::st_crs(rocas), sf::st_crs(26714))
  # Las coordenadas no cambian
  expect_equal(as.numeric(sf::st_area(rocas)), rocas$AREA, tolerance = 1e-9)
})

test_that("varias cartas se unen en una capa, con CARTA y en una misma proyecci\u00f3n", {
  geol_local()
  mensajes <- mensajes_geol("rocas", c("E14-5", "E14-2"))
  expect_identical(
    mensajes,
    c(
      paste0(
        "Descargando la capa \"rocas\" de las cartas E14-2 y E14-5 (Carta geol\u00f3gica, escala 1:250 000, serie I, de 1977 a ",
        "1989): 2.1 MB ..."
      ),
      aviso_union_geol(2)
    )
  )
  rocas <- suppressMessages(sig_geol("rocas", c("E14-5", "E14-2")))
  esperar_un_mapa(rocas)
  expect_identical(
    names(rocas),
    c(
      "CARTA", "AREA", "PERIMETER", "CLAVE", "FC", "ENTIDAD", "CLASE", "TIPO", "ERA", "DIV_ERA", "SISTEMA", "UNION_SIST",
      "SERIE", "UNION_SER", "GEOMETRY"
    )
  )
  expect_identical(rocas$CARTA, rep(c("E14-2", "E14-5"), c(3, 2)))
  expect_identical(sf::st_crs(rocas), sf::st_crs(6372))
  expect_identical(basename(attr(rocas, "fuente")), c("702825674595_s.zip", "702825674625_s.zip"))
  expect_identical(attr(rocas, "row.names"), 1:5)
  # Lo demas es lo de cada carta
  una <- sf::st_drop_geometry(suppressMessages(sig_geol("rocas", "E14-2")))
  comunes <- setdiff(names(rocas), c("CARTA", "GEOMETRY"))
  expect_identical(sf::st_drop_geometry(rocas)[1:3, comunes], una[comunes], ignore_attr = TRUE)
  # Un factor vale por su texto, como en el `estado` de las demas funciones
  expect_identical(suppressMessages(sig_geol(factor("rocas"), factor(c("E14-5", "E14-2")))), rocas)
  # Los puntos no quedan cortados en el limite: el mensaje no lo dice
  expect_identical(mensajes_geol("sitios_geologicos", c("E14-5", "E14-2"))[2:3], aviso_union_geol(2, orillas = FALSE))
  expect_identical(mensajes_geol("estructuras", c("E14-5", "E14-2"))[2:3], aviso_union_geol(2))
  # El ejemplo de la ayuda: las que tocan un poligono, en la misma proyeccion
  cuadro <- sf::st_buffer(sf::st_centroid(sf::st_geometry(rocas)[4]), 1000)
  expect_identical(nrow(rocas[cuadro, ]), 1L)
})

test_that("las cartas vecinas casan en su l\u00edmite, tambi\u00e9n entre dos zonas UTM", {
  geol_local()
  rocas <- suppressMessages(sig_geol("rocas", c("E13-3", "E14-1", "E14-2", "E14-5")))
  vertices <- function(carta) {
    unique(sf::st_coordinates(rocas[rocas$CARTA == carta, ])[, 1:2])
  }
  # Vertices de una carta que otra tiene a menos de `metros`
  comunes <- function(a, b, metros) {
    a <- vertices(a)
    b <- vertices(b)
    sum(apply(a, 1, function(punto) min(sqrt(colSums((t(b) - punto)^2))) < metros))
  }
  # En la misma zona, los tres vertices del limite son los mismos
  expect_identical(comunes("E14-2", "E14-5", 1e-6), 3L)
  expect_identical(comunes("E14-1", "E14-2", 1e-6), 3L)
  # En zonas distintas vienen redondeados al milimetro
  expect_identical(comunes("E13-3", "E14-1", 0.005), 3L)
  expect_identical(comunes("E13-3", "E14-2", 1000), 0L)
})

test_that("la transformaci\u00f3n es la del registro EPSG para M\u00e9xico, en cualquier equipo", {
  geol_local()
  rocas <- suppressMessages(sig_geol("rocas", c("E14-2", "E14-5")))
  # La esquina de cuatro cartas, 100 grados oeste y 19 norte en NAD27, calculada aparte: de
  # geograficas a geocentricas con el elipsoide de Clarke, el desplazamiento de EPSG:1187
  # (-12, 130, 190) y de regreso con el GRS80
  geocentricas <- function(longitud, latitud, a, f) {
    e2 <- f * (2 - f)
    n <- a / sqrt(1 - e2 * sin(latitud)^2)
    c(n * cos(latitud) * cos(longitud), n * cos(latitud) * sin(longitud), n * (1 - e2) * sin(latitud))
  }
  radianes <- pi / 180
  xyz <- geocentricas(-100 * radianes, 19 * radianes, 6378206.4, 1 - 6356583.8 / 6378206.4) + c(-12, 130, 190)
  a <- 6378137
  e2 <- (2 - 1 / 298.257222101) / 298.257222101
  longitud <- atan2(xyz[2], xyz[1])
  p <- sqrt(xyz[1]^2 + xyz[2]^2)
  latitud <- atan2(xyz[3], p * (1 - e2))
  for (i in 1:10) {
    n <- a / sqrt(1 - e2 * sin(latitud)^2)
    latitud <- atan2(xyz[3] + e2 * n * sin(latitud), p)
  }
  # Y la Conica Conforme de Lambert, con las formulas de Snyder
  m <- function(x) cos(x) / sqrt(1 - e2 * sin(x)^2)
  t <- function(x) {
    e <- sqrt(e2)
    tan(pi / 4 - x / 2) / ((1 - e * sin(x)) / (1 + e * sin(x)))^(e / 2)
  }
  uno <- 17.5 * radianes
  dos <- 29.5 * radianes
  k <- log(m(uno) / m(dos)) / log(t(uno) / t(dos))
  f <- m(uno) / (k * t(uno)^k)
  radio <- a * f * t(latitud)^k
  angulo <- k * (longitud + 102 * radianes)
  esquina <- c(2500000 + radio * sin(angulo), a * f * t(12 * radianes)^k - radio * cos(angulo))
  vertices <- sf::st_coordinates(rocas)[, 1:2]
  distancia <- sqrt((vertices[, 1] - esquina[1])^2 + (vertices[, 2] - esquina[2])^2)
  # Los vertices de las muestras estan al milimetro
  expect_lt(min(distancia), 0.005)
  # Sin el cambio de datum estaria a 82 metros
  sin_datum <- as.numeric(sf::sf_project("EPSG:6365", "EPSG:6372", matrix(c(-100, 19), 1)))
  expect_gt(sqrt(sum((sin_datum - esquina)^2)), 80)
})

test_that("\"nacional\" une todas las cartas que traen la capa", {
  servidor <- geol_local()
  solo_muestras_geol()
  rocas <- suppressMessages(sig_geol("rocas", "nacional"))
  expect_identical(unique(rocas$CARTA), cartas_geol)
  expect_identical(nrow(rocas), 15L)
  expect_length(attr(rocas, "fuente"), 7)
  # Una sola clase de cada columna, aunque una carta la traiga vacia
  expect_type(rocas$CLAVE, "character")
  expect_type(rocas$SERIE, "character")
  mensajes <- mensajes_geol("estructuras", "nacional")
  expect_identical(mensajes[2:3], aviso_union_geol(6))
  expect_match(mensajes[1], "^Descargando la capa \"estructuras\" de las cartas E13-3, E14-1, E14-2, E14-5, E14-7 y F16-10 ")
  # Pedirlas una por una da lo mismo
  expect_identical(suppressMessages(sig_geol("rocas", rev(cartas_geol))), rocas)
})

# Lo que corrige la funcion ---------------------------------------------------------------------------------

test_that("la magnitud de los sismos se toma de la geometr\u00eda donde falta, con un aviso", {
  geol_local()
  mensajes <- mensajes_geol("sismos")
  expect_identical(
    mensajes[2],
    paste0(
      "En 2 de los 5 sismos, el INEGI dej\u00f3 la magnitud en \"N/D\" y la escribi\u00f3 en la tercera coordenada del punto: ",
      "sig_geol() la pasa a `MAGNITUD`."
    )
  )
  sismos <- suppressMessages(sig_geol("sismos"))
  # La cuarta no la trae en ningun lado
  expect_identical(sismos$MAGNITUD, c("5.5", "8.2", "4", "N/D", "3.9"))
  # La geometria no cambia
  expect_identical(unname(sf::st_coordinates(sismos)[, 3]), c(0, 8.2, 4, 0, 0))
  # En lugar de la enie, el INEGI dejo un signo en las referencias a Puerto Penasco
  expect_identical(sismos$LOCALIDAD[5], "71 km al NOROESTE de PUERTO PE\u00d1ASCO, SON")

  # Una edicion corregida no se toca, y no hay aviso
  punto <- function(...) sf::st_sfc(lapply(list(...), sf::st_point))
  completa <- sf::st_sf(MAGNITUD = c("5.5", "4.1"), geometry = punto(c(1, 1, 0), c(2, 2, 7)))
  expect_identical(geol_completar_magnitud(completa), list(datos = completa, completados = 0L))
  plana <- sf::st_sf(MAGNITUD = "N/D", geometry = punto(c(1, 1)))
  expect_identical(geol_completar_magnitud(plana), list(datos = plana, completados = 0))
  sin_columna <- sf::st_sf(OTRA = "N/D", geometry = punto(c(1, 1, 5)))
  expect_identical(geol_completar_magnitud(sin_columna)$datos, sin_columna)
  vacia <- sf::st_sf(MAGNITUD = c(NA, "N/D"), geometry = punto(c(1, 1, 6.25), c(2, 2, 3)))
  expect_identical(geol_completar_magnitud(vacia)$datos$MAGNITUD, c("6.2", "3"))
  # Un entero se escribe como los que ya trae la columna
  con_cero <- sf::st_sf(MAGNITUD = c("5.0", "N/D", "N/D"), geometry = punto(c(1, 1, 0), c(2, 2, 4), c(3, 3, 8.2)))
  expect_identical(geol_completar_magnitud(con_cero)$datos$MAGNITUD, c("5.0", "4.0", "8.2"))
  expect_null(geol_mensaje_magnitud(0, 5))
  expect_match(geol_mensaje_magnitud(115351, 172423), "^En 115,351 de los 172,423 sismos")
})

test_that("las capas del inventario avisan que su cobertura no es pareja", {
  geol_local()
  aviso <- function(entidades) {
    paste0(
      "La capa tiene registros de ", entidades, " entidades, y no todas con el mismo detalle. Que un lugar no tenga ",
      "registros no significa que ah\u00ed no ocurra el fen\u00f3meno: ver ?sig_geol."
    )
  }
  expect_identical(mensajes_geol("movimientos")[2], aviso(3))
  # "Tabasco, Chiapas" son dos, y Tabasco se repite
  expect_identical(mensajes_geol("inundaciones")[2], aviso(3))
  for (capa in c("subsidencia", "sitios_subsidencia", "colapsos")) {
    expect_match(mensajes_geol(capa)[2], "no todas con el mismo detalle", info = capa)
  }
  # El mar y lo no disponible no son entidades
  expect_identical(geol_mensaje_cobertura(data.frame(ENTIDAD = c("Oaxaca", "N", "N/D", NA, "Oaxaca, Puebla"))), aviso(2))
  expect_null(geol_mensaje_cobertura(data.frame(TIPO = "Falla")))
  for (capa in c("volcanes", "erosion_costera", "zonas_inundacion")) {
    expect_length(mensajes_geol(capa), 2)
  }
})

test_that("las filas repetidas de las minas se conservan y se cuentan", {
  geol_local()
  expect_identical(
    mensajes_geol("minas")[2],
    paste0(
      "2 de las 7 filas repiten a otra: el mismo punto y los mismos datos, con otro n\u00famero de registro. ",
      "Qu\u00edtalas antes de contar: ver ?sig_geol."
    )
  )
  minas <- suppressMessages(sig_geol("minas"))
  expect_identical(nrow(minas), 7L)
  expect_null(geol_mensaje_repetidos(minas[c(1, 3, 5, 6, 7), ]))
})

test_that("la tasa de las playas se explica", {
  geol_local()
  expect_identical(
    mensajes_geol("playas")[2],
    paste0(
      "`TASA` no siempre es una medici\u00f3n: trae 0 en las 3 l\u00edneas con acreci\u00f3n o sin dato, y 1 en 2 de las ",
      "estables. L\u00e9ela junto con `CONDICION`: ver ?sig_geol."
    )
  )
  expect_identical(suppressMessages(sig_geol("playas"))$TASA, c("0", "3000", "0", "0", "1", "1", "250"))
  # Si el INEGI la corrige, deja de salir
  expect_null(geol_mensaje_tasa(data.frame(TASA = c("12", "250"), CONDICION = c("Aguda", "Estable"))))
  expect_null(geol_mensaje_tasa(data.frame(TASA = "1", CONDICION = "Aguda")))
  expect_null(geol_mensaje_tasa(data.frame(CONDICION = "Aguda")))
})

# Texto de la petrografia ---------------------------------------------------------------------------------------

test_that("el texto da\u00f1ado de la petrograf\u00eda se repara, con un aviso", {
  geol_local()
  mensajes <- mensajes_geol("muestras_sedimentarias")
  expect_identical(
    mensajes[2],
    paste0(
      "El INEGI public\u00f3 esta capa con un signo cualquiera en lugar de cada letra con acento (\"aloqu,mica\"): sig_geol() ",
      "repuso la letra en 31 celdas. En 9 el texto se corta donde iba el acento, y lo que segu\u00eda no est\u00e1 en el ",
      "archivo: ver ?sig_geol."
    )
  )
  datos <- suppressMessages(sig_geol("muestras_sedimentarias"))
  expect_identical(datos$NOM_ESTADO, c(
    "Nuevo Le\u00f3n", "Yucat\u00e1n", "M\u00e9xico", "Ciudad de M\u00e9xico", "San Luis Potos\u00ed", "Quer\u00e9taro", "Sonora"
  ))
  # "Marr" se queda: la palabra completa no esta en la columna. "Caf" si
  expect_identical(datos$COLOR, c(
    "Gris", "Caf\u00e9 claro", "Marr", "Blanco crema", "Gris m\u00e1s oscuro", "Rojo", "Caf\u00e9"
  ))
  expect_identical(datos$TEXT_MACRO, c(
    "Pel\u00edtica", "Cl\u00e1stica", "Pel\u00edtica", "N/D", NA, "Psam\u00edtica", "Cl\u00e1stica"
  ))
  expect_identical(datos$MINERALES, c(
    "Arcillas,  \u00d3xidos", "Arcillas", "S\u00edlice", "\u00d3xidos", "Cuarzo,  s\u00edlice", "N/D", "Calcita"
  ))
  expect_identical(datos$ALOQUIMIC, c(
    "Aloqu\u00edmicos", "Oolitos", "F\u00f3siles", "N/D", "Foramin\u00edferos", "Fragmentos fosil", "N/D"
  ))
  # "esta" y "mayor a" tienen dos lecturas: no cambian
  expect_identical(datos$DESC_MUEST, c(
    "La roca est\u00e1 fracturada en esta parte", "Mayor a 2 mm", "Roca de la formaci\u00f3n M\u00e9ndez", "Roca de la regi",
    "Vetillas de calcita", "Seg\u00fan el reporte.  \u00d3xidos en las fracturas", "N/D"
  ))
  expect_identical(datos$CLASIF, c(
    "Lutita", "Caliza fosil\u00edfera", "Caliza", "Arenisca", "Lutita", "Caliza fosil\u00edfera", "Caliza"
  ))
  expect_identical(datos$OBSERVA, c(
    "Cavidades de disoluci\u00f3n", "Cavidades por disoluci\u00f3n", "Se observ", "La estratificaci\u00f3n es horizontal",
    "Roca (\u00cdgnea)", "Roca con estratificaci\u00f3n", "N/D"
  ))
  # Las claves no se tocan
  expect_identical(datos$CVE_CARTA, c("G147", "F1610", "E142", "E142", "F144", "F148", "H125"))

  fosiles <- suppressMessages(sig_geol("muestras_fosiles"))
  expect_identical(fosiles$NOM_ESTADO, c("Quer\u00e9taro", "Michoac\u00e1n de Ocampo", "Hidalgo"))
  expect_identical(fosiles$MICROFACIE[1], "Micr\u00edtica de radiolarios")
  expect_identical(fosiles$MEDIO_SED, c("N/D", "Marino pel\u00e1gico", "Marino ner"))
  expect_identical(fosiles$POS_CRONO, c("Albiano", "Jur\u00e1sico superior", "Cret\u00e1cico"))
  expect_s3_class(fosiles$FECHA, "Date")
})

test_that("las capas de petrograf\u00eda sin da\u00f1o no cambian", {
  geol_local()
  for (capa in c("muestras_igneas", "muestras_metamorficas")) {
    expect_length(mensajes_geol(capa), 2)
  }
  igneas <- suppressMessages(sig_geol("muestras_igneas"))
  expect_identical(igneas$MINERALES, c("Ferromagnesianos,  \u00d3xidos", "Feldespatos"))
  expect_true(geol_texto_danado(c("Pel1tica", "Gris", NA)))
  # Con un solo acento, el archivo ya esta corregido
  expect_false(geol_texto_danado(c("Pel1tica", "Pel\u00edtica")))
  expect_false(geol_texto_danado(c("Gris", "Banco 3", "2 mm", "H125", NA)))
  expect_false(geol_texto_danado(character()))
  sana <- sf::st_sf(TEXTO = c("Caf\u00e9", "disoluci"), geometry = sf::st_sfc(sf::st_point(1:2), sf::st_point(1:2)))
  expect_identical(geol_reparar_texto(sana), list(datos = sana, cambios = NULL))
})

test_that("geol_reponer_letras() solo cambia las palabras de la lista", {
  reponer <- function(...) geol_reponer_letras(c(...))
  expect_identical(reponer("aloqu,mica", "ALOQU,MICA", "Aloqu mica"), c("aloqu\u00edmica", "ALOQU\u00edMICA", "Aloqu\u00edmica"))
  # Sin el acento, tambien
  expect_identical(reponer("silice", "Silice"), c("s\u00edlice", "S\u00edlice"))
  # Dentro de otra palabra, no
  expect_identical(reponer("microaloqu,mica", "aloqu,micamente"), c("microaloqu,mica", "aloqu,micamente"))
  # Con otra letra en el lugar del acento es otra palabra
  expect_identical(reponer("este", "esto", "est9", "est!", "rio", "r7o", "termino", "t3rmino"), c(
    "este", "esto", "est\u00e1", "est\u00e1", "rio", "r\u00edo", "termino", "t\u00e9rmino"
  ))
  # Dos palabras que parecen una con un signo
  expect_identical(reponer("as, como", "r o", "ser7a"), c("as\u00ed como", "r o", "ser7a"))
  expect_identical(reponer(NA, "Gris", ""), c(NA, "Gris", ""))
  # La mayuscula sale de la posicion
  expect_identical(
    reponer("4xidos", "Con 4xidos", "Cuarzo, 4xidos, 1gneas", "cuarzo, 4xidos", "Roca. 1gnea"),
    c("\u00d3xidos", "Con \u00f3xidos", "Cuarzo, \u00d3xidos, \u00cdgneas", "cuarzo, \u00f3xidos", "Roca. \u00cdgnea")
  )
})

test_that("geol_completar_finales() completa si solo hay una palabra posible en la columna", {
  completar <- function(...) geol_completar_finales(c(...))$textos
  expect_identical(completar("Por disoluci", "La disoluci\u00f3n"), c("Por disoluci\u00f3n", "La disoluci\u00f3n"))
  expect_identical(completar("Por disoluci", "Gris"), c("Por disoluci", "Gris"))
  # "observ" puede ser dos palabras de la lista: se decide con las que estan
  expect_identical(completar("Se observ", "No se observ\u00f3 cuarzo")[1], "Se observ\u00f3")
  expect_identical(completar("Se observ", "No se observ\u00f3 cuarzo", "Observ\u00e1ndose caliza")[1], "Se observ")
  expect_identical(geol_completar_finales(c("Por disoluci", "Marr", "Marr", "Gris", NA))$cortadas, 3L)
  expect_identical(geol_final(c("La CUARC", "2 mm", "", "X.")), c("cuarc", "mm", "", ""))
})

test_that("geol_reponer_entidades() reconoce los nombres con un signo o cortados", {
  expect_identical(
    geol_reponer_entidades(c("M9xico", "Mexico", "Ciudad de M", "Michoac n de Ocampo", "Nuevo Le", "Potos", "M", NA, "Puebla")),
    c(
      "M\u00e9xico", "M\u00e9xico", "Ciudad de M\u00e9xico", "Michoac\u00e1n de Ocampo", "Nuevo Le\u00f3n", "Potos", "M", NA,
      "Puebla"
    )
  )
  # Son las entidades que llevan acento
  nombres <- inegi_estados()$nombre
  expect_setequal(sub(" de Ocampo$", "", geol_entidades()), sub(" de Ocampo$", "", nombres[grepl("[^ -~]", nombres)]))
})

test_that("las palabras de la lista llevan una sola letra con acento y no se repiten", {
  palabras <- geol_interno$palabras
  expect_named(palabras, c("palabra", "salvo", "signos", "corte"))
  expect_identical(nrow(palabras), 451L)
  expect_identical(anyDuplicated(palabras$palabra), 0L)
  raras <- lengths(regmatches(palabras$palabra, gregexpr("[^a-z ]", palabras$palabra)))
  expect_identical(unique(raras), 1L)
  expect_true(all(palabras$signos %in% c("si", "no")) && all(palabras$corte %in% c("si", "no")))
  expect_true(all(grepl("^[a-z]*$", palabras$salvo)))
  # Cada una se repara a si misma, con un numero en el lugar del acento
  danadas <- sub("[^a-z ]", "7", palabras$palabra)
  expect_identical(tolower(geol_reponer_letras(danadas)), palabras$palabra)
  # Con una letra que forma otra palabra, no
  salvo <- palabras[nzchar(palabras$salvo), ]
  for (i in seq_len(nrow(salvo))) {
    otras <- vapply(strsplit(salvo$salvo[i], "")[[1]], function(letra) sub("[^a-z ]", letra, salvo$palabra[i]), "")
    expect_false(any(tolower(geol_reponer_letras(otras)) == salvo$palabra[i]), info = salvo$palabra[i])
  }
})

# Ediciones ----------------------------------------------------------------------------------------------------------

test_that("si el INEGI publica otra edici\u00f3n de una capa, se dice y se devuelve la primera", {
  geol_local()
  capas <- registro_paquete()$geol_capas
  volcanes <- suppressMessages(sig_geol("volcanes"))
  local_registro(geol_capas = agregar_filas(capas, capas$capa == "volcanes", edicion = 2030L, ruta = "/contenidos/no_existe.zip"))
  mensajes <- mensajes_geol("volcanes")
  expect_identical(
    mensajes[2],
    paste(
      "El INEGI public\u00f3 otra edici\u00f3n de esta capa, de 2030, que esta versi\u00f3n de importinegi todav\u00eda no",
      "descarga."
    )
  )
  expect_identical(suppressMessages(sig_geol("volcanes")), volcanes)
  expect_length(mensajes_geol("fallas"), 2)
})

test_that("los avisos se escriben igual en una sesi\u00f3n con coma decimal", {
  withr::local_options(OutDec = ",")
  expect_no_warning(mensaje <- geol_mensaje_magnitud(115351, 172423))
  expect_match(mensaje, "115,351 de los 172,423", fixed = TRUE)
  expect_identical(geol_numero(1077), "1,077")
})
