# Las muestras de fixtures/suelos las genera data-raw/muestras_suelos.R.

# Mensajes de una llamada a sig_suelos(), sin el salto de linea final.
mensajes_suelos <- function(...) {
  sub("\n$", "", testthat::capture_messages(sig_suelos(...)))
}

# Las siete capas del registro.
capas_suelos <- list(
  list(1980, "perfiles"), list(2002, "suelos"), list(2002, "perfiles"), list(2008, "erosion"),
  list(2008, "sitios_erosion"), list(2013, "suelos"), list(2013, "perfiles")
)

# Mensaje final de casi todas las capas.
aviso_suelos <- paste0(
  "Proyecci\u00f3n cartogr\u00e1fica de la capa: C\u00f3nica Conforme de Lambert (en metros), con datum ITRF92. ",
  "Equivale a EPSG:6362."
)
aviso_suelos_asignada <- paste0(
  "El archivo no declara su proyecci\u00f3n cartogr\u00e1fica: se asign\u00f3 la que indican los metadatos del INEGI, ",
  "C\u00f3nica Conforme de Lambert (en metros), con datum "
)

# Cierre de los errores de `year`.
disponibles_suelos <- paste(
  "A\u00f1os disponibles en sig_suelos(): 1980, 2002, 2008, 2013.", "Son el primer a\u00f1o del periodo de cada serie."
)

# Series y capas ------------------------------------------------------------------------

test_that("el registro tiene las cuatro series con su periodo y sus capas", {
  ediciones <- suelos_ediciones()
  expect_identical(ediciones$year, c(1980L, 2002L, 2008L, 2013L))
  expect_identical(ediciones$hasta, c(1998L, 2007L, 2012L, 2020L))
  expect_identical(ediciones$base, c("serie I", "serie II", "erosi\u00f3n", "serie III"))
  expect_identical(unique(ediciones$formato), "shp")
  capas <- suelos_capas()
  expect_identical(paste(capas$year, capas$capa), vapply(capas_suelos, function(caso) paste(caso[[1]], caso[[2]]), ""))
  expect_identical(suelos_vocabulario(), c("suelos", "perfiles", "erosion", "sitios_erosion"))
  # Solo dos archivos no declaran su proyeccion
  expect_identical(which(nzchar(capas$proyeccion)), 1:2)
})

test_that("sig_suelos() exige el a\u00f1o y lista los disponibles", {
  # La forma comun de los errores de `year`
  expect_error(sig_suelos(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles_suelos), fixed = TRUE)
  expect_error(sig_suelos(capa = "suelos"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_suelos(NULL, "suelos"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_suelos(NA, "suelos"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_suelos(c(2002, 2013), "suelos"), "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)")
  expect_error(sig_suelos(2000, "suelos"), paste("`year = 2000` no est\u00e1 disponible.", disponibles_suelos), fixed = TRUE)
  expect_error(sig_suelos("abc", "suelos"), paste("`year = \"abc\"` no es un a\u00f1o.", disponibles_suelos), fixed = TRUE)
  expect_error(sig_suelos(2013.5, "suelos"), "`year = 2013.5` no es un a\u00f1o.", fixed = TRUE)
  expect_error(sig_suelos(TRUE, "suelos"), "`year = TRUE` no es un a\u00f1o")
  # Terminan con la fecha del registro
  expect_error(sig_suelos(2000, "suelos"), "Registro consultado: [0-9-]{10}[.]$")
  # El año se puede escribir como texto
  expect_identical(suelos_edicion("2013")$base, "serie III")
  expect_identical(suelos_edicion(1980)$base, "serie I")
})

test_that("un a\u00f1o del periodo se explica con el primero", {
  casos <- list(
    c(1998, "serie I", 1980, 1998), c(1985, "serie I", 1980, 1998), c(2007, "serie II", 2002, 2007),
    c(2009, "erosi\u00f3n", 2008, 2012), c(2020, "serie III", 2013, 2020)
  )
  for (caso in casos) {
    expect_error(
      sig_suelos(as.numeric(caso[1]), "suelos"),
      paste0(
        "`year = ", caso[1], "` no est\u00e1 disponible. El periodo de la ", caso[2], " va de ", caso[3], " a ", caso[4],
        " y se pide con su primer a\u00f1o: `year = ", caso[3], "`. ", disponibles_suelos
      ),
      fixed = TRUE
    )
  }
})

test_that("un a\u00f1o de edici\u00f3n se explica con el a\u00f1o de sus series", {
  # La edicion de 2024 trae las series II y III; la de 2004, los perfiles de la I
  expect_error(
    sig_suelos(2024, "suelos"),
    paste0(
      "`year = 2024` no est\u00e1 disponible. En el cat\u00e1logo del INEGI, 2024 es la edici\u00f3n de capas que se piden con el ",
      "primer a\u00f1o de su periodo: 2002 (serie II) y 2013 (serie III). ", disponibles_suelos
    ),
    fixed = TRUE
  )
  expect_error(sig_suelos(2014, "erosion"), "El periodo de la serie III va de 2013 a 2020")
  ediciones <- registro_paquete()$suelos_ediciones
  ediciones$hasta[ediciones$year == 2013] <- 2013L
  local_registro(suelos_ediciones = ediciones)
  expect_error(sig_suelos(2014, "erosion"), "2014 es la edici\u00f3n de capas .* de su periodo: 2008 \\(erosi\u00f3n\\)[.]")
  # Otro año no lleva la nota
  expect_identical(suelos_nota_year(2000), "")
})

test_that("el n\u00famero de una serie se explica con su primer a\u00f1o", {
  for (escrito in list("III", "iii", "serie III", "Serie 3", 3, "3")) {
    expect_error(
      sig_suelos(escrito, "suelos"),
      paste0(
        "`year = ", comillas(escrito), "` no es un a\u00f1o. La serie III se pide con el primer a\u00f1o de su periodo: ",
        "`year = 2013`. ", disponibles_suelos
      ),
      fixed = TRUE
    )
  }
  expect_identical(suelos_year_de_serie(1), 1980L)
  expect_identical(suelos_year_de_serie("serie ii"), 2002L)
  # Lo que no nombra una serie sigue el error comun
  for (ajeno in list(4, 0, 99, "IX", 2013, "2013", TRUE, NULL, NA, c(1, 2), "suelos", "")) {
    expect_identical(suelos_year_de_serie(ajeno), NA_integer_)
  }
  expect_error(sig_suelos(4, "suelos"), "`year = 4` no es un a\u00f1o. A\u00f1os disponibles", fixed = TRUE)
})

test_that("una capa en el lugar del a\u00f1o se explica con la llamada corregida", {
  esperado <- function(escrita, year, capa) {
    paste0("`year = \"", escrita, "\"` no es un a\u00f1o. Si es la capa, va en `capa`: sig_suelos(", year, ", \"", capa, "\"). ")
  }
  expect_error(sig_suelos("suelos"), paste0(esperado("suelos", 2013, "suelos"), disponibles_suelos), fixed = TRUE)
  expect_error(sig_suelos("Perfiles", 2002), esperado("Perfiles", 2013, "perfiles"), fixed = TRUE)
  # La erosion es una serie y una capa: el error es el mismo
  expect_error(sig_suelos("Erosi\u00f3n"), esperado("Erosi\u00f3n", 2008, "erosion"), fixed = TRUE)
  expect_error(sig_suelos("sitios erosion"), esperado("sitios erosion", 2008, "sitios_erosion"), fixed = TRUE)
})

test_that("sig_suelos() exige la capa y lista las de la serie, con su tama\u00f1o", {
  propias <- "Capas de 2013 (serie III): \"suelos\" (162 MB), \"perfiles\" (2.4 MB)."
  expect_error(sig_suelos(2013), paste("Debes indicar la capa en `capa`.", propias), fixed = TRUE)
  expect_error(sig_suelos(2013, NULL), "Debes indicar la capa en `capa`")
  expect_error(
    sig_suelos(2013, "textura"), paste("`capa = \"textura\"` no es una opci\u00f3n v\u00e1lida.", propias), fixed = TRUE
  )
  expect_error(sig_suelos(2013, 3), paste("entre comillas (por ejemplo, \"perfiles\").", propias), fixed = TRUE)
  expect_error(sig_suelos(2013, c("suelos", "perfiles")), "Falta indicar el argumento `capa`")
  expect_error(sig_suelos(2013, NA_character_), "Falta indicar el argumento `capa`")
  expect_identical(suelos_lista_capas(1980), "Capas de 1980 (serie I): \"perfiles\" (863 KB).")
  expect_identical(
    suelos_lista_capas(2008), "Capas de 2008 (erosi\u00f3n): \"erosion\" (188 MB), \"sitios_erosion\" (410 KB)."
  )
})

test_that("`capa` no distingue may\u00fasculas, acentos, espacios ni guiones bajos", {
  elegida <- function(capa, year) suelos_capa(capa, suelos_edicion(year))$capa
  expect_identical(elegida("SUELOS", 2013), "suelos")
  expect_identical(elegida("Erosi\u00f3n", 2008), "erosion")
  expect_identical(elegida(" Sitios Erosi\u00f3n ", 2008), "sitios_erosion")
  for (caso in capas_suelos) {
    expect_identical(elegida(caso[[2]], caso[[1]]), caso[[2]], info = paste(caso, collapse = " "))
  }
})

test_that("una capa que no existe en la serie se explica", {
  expect_error(
    sig_suelos(1980, "suelos"),
    paste0(
      "1980 (serie I) no tiene la capa \"suelos\", que est\u00e1 en 2002 (serie II) y 2013 (serie III). El INEGI publica los ",
      "pol\u00edgonos de esa serie solo por carta, no de todo el pa\u00eds. Capas de 1980 (serie I): \"perfiles\" (863 KB)."
    ),
    fixed = TRUE
  )
  expect_error(
    sig_suelos(2013, "erosion"),
    paste0(
      "2013 (serie III) no tiene la capa \"erosion\", que est\u00e1 en 2008 (erosi\u00f3n). Capas de 2013 (serie III): \"suelos\" ",
      "(162 MB), \"perfiles\" (2.4 MB)."
    ),
    fixed = TRUE
  )
  # Lo de las cartas es solo de la serie I
  mensaje <- conditionMessage(expect_error(
    sig_suelos(2008, "suelos"), "2008 (erosi\u00f3n) no tiene la capa \"suelos\", que est\u00e1 en 2002 (serie II) y 2013", fixed = TRUE
  ))
  expect_no_match(mensaje, "carta")
  expect_identical(suelos_nombrar(c(1980, 2002, 2013)), "1980 (serie I), 2002 (serie II) y 2013 (serie III)")
})

test_that("bases_importinegi() lista las series de Suelos", {
  suelos <- bases_importinegi("sig_suelos")
  expect_identical(suelos$year, c(1980L, 2002L, 2008L, 2013L))
  expect_identical(suelos$base, c("serie I", "serie II", "erosi\u00f3n", "serie III"))
  expect_identical(suelos$descripcion[4], "Suelos, escala 1:250 000, serie III (2013 a 2020)")
  expect_identical(suelos$descripcion[3], "Erosi\u00f3n del suelo, escala 1:250 000 (2008 a 2012)")
  expect_identical(suelos$tablas, c("perfiles", "suelos, perfiles", "erosion, sitios_erosion", "suelos, perfiles"))
  # El peso de las capas, no el de los zip: el de los perfiles de la serie II pesa 1.2 GB
  expect_equal(suelos$tamano_mb, c(0.8, 169.6, 188.4, 164.4))
  expect_true(all(is.na(suelos$modulo)))
  expect_identical(unique(suelos$cobertura), "nacional")
  expect_identical(unique(suelos$formato), "shp")
  expect_identical(bases_importinegi("suelos"), suelos)
  expect_identical(bases_importinegi("sig_suelos()", 2008)$base, "erosi\u00f3n")
  # Va entre la Red Nacional de Caminos y Uso del Suelo y Vegetacion
  proyectos <- unique(bases_importinegi()$proyecto)
  expect_identical(proyectos[match("sig_rnc", proyectos) + 0:2], c("sig_rnc", "sig_suelos", "sig_topo"))
})

# Descarga por capa -------------------------------------------------------------------------

test_that("descarga solo los archivos de la capa pedida", {
  servidor <- suelos_local()
  zip <- muestra("suelos/producto_702825266707_s.zip")
  partes <- usyv_archivos_capa(zip_indice_local(zip), "perfiles_serieii")
  expect_setequal(partes$extension, c("shp", "shx", "dbf", "prj"))
  antes <- descargas_sig(servidor)
  mensajes <- mensajes_suelos(2002, "perfiles")
  despues <- descargas_sig(servidor)
  expect_identical(
    mensajes[1],
    "Descargando la capa \"perfiles\" de Suelos (serie II, 2002 a 2007): 1 KB (es una parte de 702825266707_s.zip) ..."
  )
  # El indice, en dos solicitudes cuando no cabe en la primera, y los archivos de la capa.
  # Nunca el producto completo, que trae fotografias
  expect_lte(despues$solicitudes - antes$solicitudes, 4)
  expect_lt(sum(partes$comprimido), file.size(zip) / 2)
  # Otra capa del mismo producto: el indice ya se tiene
  suppressMessages(sig_suelos(2008, "erosion"))
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(sig_suelos(2008, "sitios_erosion"))
  expect_identical(descargas_sig(servidor)$solicitudes, antes + 1)
})

test_that("una carpeta con espacios se pide bien", {
  capas <- registro_paquete()$suelos_capas
  con_espacio <- grepl("%20", capas$ruta, fixed = TRUE)
  expect_identical(paste(capas$year, capas$capa)[con_espacio], c("2002 suelos", "2013 suelos", "2013 perfiles"))
  expect_false(any(grepl(" ", capas$ruta, fixed = TRUE)))
  suelos_local()
  suelos <- suppressMessages(sig_suelos(2002, "suelos"))
  expect_match(attr(suelos, "fuente"), "/Edafologia_hist/1_250_000/serie%20II/794551131916_s[.]zip$")
  # El nombre del archivo, dentro del zip, tambien trae un espacio
  copia <- file.path(tempdir(), "importinegi", "suelos", "suelos_2002_suelos.zip")
  expect_setequal(utils::unzip(copia, list = TRUE)$Name, paste0("suelos.", c("dbf", "shp", "shx")))
})

test_that("la capa descargada se conserva durante la sesi\u00f3n", {
  servidor <- suelos_local()
  primera <- suppressMessages(sig_suelos(2013, "suelos"))
  antes <- descargas_sig(servidor)$solicitudes
  expect_identical(
    mensajes_suelos(2013, "suelos"),
    c("Usando la copia local de la capa \"suelos\" de Suelos (serie III, 2013 a 2020).", aviso_suelos)
  )
  expect_identical(suppressMessages(sig_suelos("2013", "Suelos")), primera)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # No quedan archivos sueltos en la carpeta temporal
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
  expect_identical(list.files(file.path(tempdir(), "importinegi", "suelos")), "suelos_2013_suelos.zip")
})

test_that("con importinegi.cache = TRUE las capas se conservan entre sesiones", {
  servidor <- suelos_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  expect_identical(suelos_ruta_local("x.zip"), file.path(carpeta, "suelos", "x.zip"))
  capa <- suppressMessages(sig_suelos(2002, "perfiles"))
  expect_true(es_zip(file.path(carpeta, "suelos", "suelos_2002_perfiles.zip")))
  # En otra sesion no hay nada en la memoria, y no hace falta el servidor
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  suppressMessages(expect_message(otra <- sig_suelos(2002, "perfiles"), "Usando la copia local de la capa \"perfiles\""))
  expect_identical(otra, capa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # La opcion se revisa antes de descargar
  options(importinegi.cache = "si")
  expect_error(sig_suelos(2013, "perfiles"), "La opci\u00f3n `importinegi.cache` debe ser TRUE o FALSE.", fixed = TRUE)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("un producto incompleto o con otra forma se reporta", {
  suelos_local()
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    partes <- archivos(indice, archivo)
    partes[partes$extension != "shx", ]
  })
  expect_error(
    suppressMessages(sig_suelos(2013, "suelos")),
    "794551118313_s[.]zip no tiene la estructura esperada: no contiene completa la capa \"suelos\"[.] Puedes reportarlo"
  )
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) NULL)
  expect_error(suppressMessages(sig_suelos(2013, "perfiles")), "no contiene completa la capa \"perfiles\"")
})

test_that("un producto que el INEGI ya no publica se reporta", {
  suelos_local()
  capas <- registro_paquete()$suelos_capas
  capas$ruta <- sub("794551118313", "000000000000", capas$ruta)
  local_registro(suelos_capas = capas)
  expect_error(suppressMessages(sig_suelos(2013, "suelos")), "El INEGI no tiene publicado el archivo .*000000000000_s[.]zip")
})

test_that("una copia da\u00f1ada no se conserva", {
  suelos_local()
  suppressMessages(sig_suelos(2013, "perfiles"))
  copia <- file.path(tempdir(), "importinegi", "suelos", "suelos_2013_perfiles.zip")
  # Se trunca el DBF dentro de la copia: el zip sigue siendo valido, pero su contenido no se
  # puede extraer completo
  fuente <- zip_fuente_local(muestra("suelos/producto_794551118313_s.zip"))
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), "conj_nac_inf_edaf_esc_250k_ser_III_pto")
  partes$comprimido[partes$extension == "dbf"] <- partes$comprimido[partes$extension == "dbf"] - 30
  zip_fuente_empacar(fuente, partes, paste0("perfiles.", partes$extension), copia)
  expect_error(
    suppressMessages(sig_suelos(2013, "perfiles")),
    "La capa \"perfiles\" de 2013 lleg\u00f3 incompleta o da\u00f1ada \\(.*\\)[.] Intenta de nuevo[.]"
  )
  expect_false(file.exists(copia))
  # La siguiente llamada la descarga otra vez
  suppressMessages(expect_message(capa <- sig_suelos(2013, "perfiles"), "Descargando la capa \"perfiles\""))
  esperar_un_mapa(capa)
})

test_that("avisa antes de las descargas de m\u00e1s de 50 MB, con el tama\u00f1o que da el \u00edndice", {
  suelos_local()
  local_mocked_bindings(rnc_limite_aviso = function() 100)
  mensajes <- mensajes_suelos(2008, "erosion")
  expect_identical(
    mensajes[1],
    "La capa pesa 1 KB y ocupa 7 KB en el disco mientras se lee: la descarga y la lectura pueden tardar varios minutos."
  )
  expect_match(mensajes[2], "^Descargando la capa \"erosion\" de Suelos [(]erosi\u00f3n, 2008 a 2012[)]")
  # Con la capa ya descargada no hay aviso
  expect_false(any(grepl("en el disco mientras se lee", mensajes_suelos(2008, "erosion"))))
  # Tampoco debajo del limite
  local_mocked_bindings(rnc_limite_aviso = function() 50 * 1024^2)
  expect_match(mensajes_suelos(2013, "suelos")[1], "^Descargando la capa")
  # Las tres capas de poligonos lo pasan, y las de puntos no
  capas <- suelos_capas()
  expect_identical(capas$bytes_capa > rnc_limite_aviso(), capas$capa %in% c("suelos", "erosion"))
})

test_that("si el servidor no permite descargar una parte, se descarga el producto completo", {
  servidor <- suelos_local()
  atender_rango(servidor, FALSE)
  producto <- muestra("suelos/producto_702825004223_s.zip")
  antes <- descargas_sig(servidor)
  mensajes <- mensajes_suelos(2008, "erosion")
  despues <- descargas_sig(servidor)
  expect_identical(
    mensajes[1],
    paste0(
      "El servidor del INEGI no acept\u00f3 la descarga parcial de 702825004223_s.zip: se descarga el archivo completo ",
      "(195 MB), que se conserva durante esta sesi\u00f3n de R."
    )
  )
  # Dos solicitudes: la primera se corta al ver que llega el archivo completo
  expect_identical(despues$solicitudes - antes$solicitudes, 2)
  completo <- file.path(tempdir(), "importinegi", "suelos", "702825004223_s.zip")
  expect_identical(unname(tools::md5sum(completo)), unname(tools::md5sum(producto)))
  # La otra capa sale de esa copia, sin otra descarga
  erosion <- suppressMessages(sig_suelos(2008, "erosion"))
  suppressMessages(
    expect_message(sitios <- sig_suelos(2008, "sitios_erosion"), "Usando la copia local de 702825004223_s[.]zip")
  )
  expect_identical(descargas_sig(servidor)$solicitudes, despues$solicitudes)
  # El resultado es el mismo que con la descarga por capa
  atender_rango(servidor, TRUE)
  unlink(file.path(tempdir(), "importinegi", "suelos"), recursive = TRUE)
  memoria_borrar()
  expect_identical(suppressMessages(sig_suelos(2008, "erosion")), erosion)
  expect_identical(suppressMessages(sig_suelos(2008, "sitios_erosion")), sitios)
  expect_false(file.exists(completo))
})

# Contenido ----------------------------------------------------------------------------------

test_that("sig_suelos() devuelve siempre una sola capa, con los nombres en may\u00fasculas y su proyecci\u00f3n", {
  suelos_local()
  for (caso in capas_suelos) {
    etiqueta <- paste(caso[[1]], caso[[2]])
    mensajes <- testthat::capture_messages(capa <- sig_suelos(caso[[1]], caso[[2]]))
    esperar_un_mapa(capa)
    expect_gt(nrow(capa), 0, label = etiqueta)
    expect_identical(names(capa), toupper(names(capa)), info = etiqueta)
    expect_identical(names(capa)[ncol(capa)], "GEOMETRY", info = etiqueta)
    # Los nombres que guarda sf aparte son los mismos
    expect_identical(names(attr(capa, "agr")), setdiff(names(capa), "GEOMETRY"), info = etiqueta)
    expect_match(attr(capa, "fuente"), "/geografia/(tematicas|perfil|erosion)/.*_s[.]zip$", info = etiqueta)
    # Un solo mensaje describe la proyeccion, el ultimo
    esperado <- if (caso[[1]] == 1980) {
      paste0(aviso_suelos_asignada, "NAD27.")
    } else if (etiqueta == "2002 suelos") {
      paste0(aviso_suelos_asignada, "ITRF92. Equivale a EPSG:6362.")
    } else {
      aviso_suelos
    }
    expect_identical(sub("\n$", "", mensajes[length(mensajes)]), esperado, info = etiqueta)
    expect_identical(sum(grepl("proyecci\u00f3n cartogr\u00e1fica", mensajes, ignore.case = TRUE)), 1L, info = etiqueta)
    parametros <- crs_parametros(sf::st_crs(capa))
    expect_identical(parametros$proj, "lcc", info = etiqueta)
    expect_identical(parametros$x_0, "2500000", info = etiqueta)
    # El texto es UTF-8 valido
    texto <- sf::st_drop_geometry(capa)
    texto <- texto[vapply(texto, is.character, logical(1))]
    expect_true(all(vapply(texto, function(x) all(validUTF8(x[!is.na(x)])), logical(1))), info = etiqueta)
  }
  # Los avisos son mensajes: se pueden omitir
  expect_silent(suppressMessages(sig_suelos(2013, "perfiles")))
})

test_that("las capas son pol\u00edgonos o puntos, y en los perfiles el punto se repite por horizonte", {
  suelos_local()
  tipo <- function(year, capa) as.character(unique(sf::st_geometry_type(suppressMessages(sig_suelos(year, capa)))))
  expect_identical(tipo(2013, "suelos"), "POLYGON")
  expect_identical(tipo(2008, "erosion"), "POLYGON")
  expect_identical(tipo(2008, "sitios_erosion"), "POINT")
  perfiles <- suppressMessages(sig_suelos(2013, "perfiles"))
  expect_identical(tipo(2013, "perfiles"), "POINT")
  expect_identical(nrow(perfiles), 5L)
  expect_identical(length(unique(perfiles$ID_SITIO)), 3L)
  expect_identical(sf::st_geometry(perfiles)[[1]], sf::st_geometry(perfiles)[[2]])
  # Un perfil de 1980 no trae coordenadas: se conserva, con la geometria vacia
  antiguos <- suppressMessages(sig_suelos(1980, "perfiles"))
  expect_identical(sf::st_is_empty(antiguos), c(FALSE, FALSE, FALSE, FALSE, TRUE))
})

test_that("la columna del sodio se llama NA en las dos series", {
  suelos_local()
  de_2002 <- suppressMessages(sig_suelos(2002, "perfiles"))
  de_2013 <- suppressMessages(sig_suelos(2013, "perfiles"))
  expect_true("NA" %in% names(de_2002) && "NA" %in% names(de_2013))
  expect_false("NA." %in% names(de_2002))
  # Como dice la ayuda
  expect_identical(de_2002[["NA"]], c(0.4, 0, 0.5, 1.1, 1.2, 20.4))
  expect_identical(de_2013[["NA"]], c(0.4, 0, 0.6, 0.2, 0.3))
  # La capa se puede elegir, combinar y dibujar con esa columna
  expect_identical(names(de_2002["NA"]), c("NA", "GEOMETRY"))
  expect_identical(nrow(rbind(de_2002, de_2002)), 12L)
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  expect_no_error(plot(de_2002["NA"]))
})

test_that("los nombres de columna con acentos se leen aunque el archivo no declare su codificaci\u00f3n", {
  suelos_local()
  antes <- list.files(tempdir())
  perfiles <- suppressMessages(sig_suelos(2002, "perfiles"))
  expect_true(all(c("GEOLOG\u00cdA", "RA\u00cdCES") %in% names(perfiles)))
  expect_identical(Encoding(names(perfiles)[names(perfiles) == "RA\u00cdCES"]), "UTF-8")
  expect_identical(perfiles[["RA\u00cdCES"]], c(1L, 0L, 2L, 1L, 0L, 0L))
  expect_identical(perfiles$CALIF_PRIM[1:4], c("Endol\u00e9ptico", "Endol\u00e9ptico", "Calc\u00e1rico", "\u00c9utrico"))
  expect_identical(perfiles[["GEOLOG\u00cdA"]][1], "\u00cdgnea extrusiva")
  # No queda en la carpeta temporal la copia que se lee
  expect_length(setdiff(list.files(tempdir(), pattern = "^importinegi_"), antes), 0)
})

test_that("las marcas de \"no aplica\" se devuelven como NA; las dem\u00e1s se conservan", {
  suelos_local()
  perfiles <- suppressMessages(sig_suelos(2013, "perfiles"))
  expect_identical(perfiles$TAM_GR_LA, c(NA, NA, "Fino", NA, "Muy fino"))
  expect_identical(perfiles$CEMENTAC, c("N", "N/D", NA, "N", "N"))
  expect_identical(perfiles$HCL, c("Muy d\u00e9bil", "No disponible", "Ninguno", "Muy fuerte", "Fuerte"))
  expect_s3_class(perfiles$FECHA, "Date")
  suelos <- suppressMessages(sig_suelos(2002, "suelos"))
  expect_identical(suelos$N_CS_G1, c("Calc\u00e1rico", "Calc\u00e1rico", NA, NA))
  # "N" es ninguno, y se conserva
  expect_identical(suelos$F_SUPERF, c("PEDREGOSA", "N", NA, NA))
})

test_that("el texto de la serie I se corrige como en las dem\u00e1s funciones", {
  suelos_local()
  perfiles <- suppressMessages(sig_suelos(1980, "perfiles"))
  expect_identical(perfiles$NOMBR_250[3:4], c("CIUDAD ACU\u00d1A", "M\u00c9RIDA"))
  # Los asteriscos de un numero que falta son NA
  expect_identical(perfiles$PH, c(6.9, 7.1, NA, 7.8, 7.9))
})

# Avisos -------------------------------------------------------------------------------------

test_that("los ceros sin medici\u00f3n se conservan y se avisa cu\u00e1ntos son", {
  suelos_local()
  mensajes <- mensajes_suelos(2013, "perfiles")
  expect_identical(
    mensajes[2],
    paste0(
      "El INEGI escribe 0 donde no hizo la medici\u00f3n: 1 de los 5 horizontes trae el pH en 0. Qu\u00edtalo antes de ",
      "calcular promedios: ver ?sig_suelos."
    )
  )
  perfiles <- suppressMessages(sig_suelos(2013, "perfiles"))
  expect_identical(perfiles$PH, c(8.8, 0, 7, 7.9, 8.1))
  # En los sitios de erosion, que no traen pH, son los que suman 0 de textura
  expect_identical(
    mensajes_suelos(2008, "sitios_erosion")[2],
    paste0(
      "El INEGI escribe 0 donde no hizo la medici\u00f3n: 2 de los 4 sitios traen en 0 la arcilla, el limo y la arena. ",
      "Qu\u00edtalos antes de calcular promedios: ver ?sig_suelos."
    )
  )
  expect_identical(suppressMessages(sig_suelos(2008, "sitios_erosion"))$R, c(0L, 0L, 30L, 0L))
  # Las cifras del archivo completo de la serie III
  expect_match(
    suelos_mensaje_ceros(data.frame(PH = rep(c(0, 7), c(3359, 17355)))),
    ": 3,359 de los 20,714 horizontes traen el pH en 0. Qu\u00edtalos", fixed = TRUE
  )
  # Sin ceros, o sin esas columnas, no hay aviso
  expect_length(mensajes_suelos(1980, "perfiles"), 2)
  expect_null(suelos_mensaje_ceros(data.frame(PH = c(7, NA))))
  expect_null(suelos_mensaje_ceros(data.frame(GRUPO1 = "LP")))
  # Si el INEGI escribiera el pH como texto, no hay con que compararlo
  expect_null(suelos_mensaje_ceros(data.frame(PH = c("0", "7"))))
})

test_that("el c\u00f3digo 999 de la serie II se conserva y se avisa d\u00f3nde est\u00e1", {
  suelos_local()
  expect_identical(
    mensajes_suelos(2002, "perfiles")[3],
    "El n\u00famero 999 tampoco es una medici\u00f3n: est\u00e1 en el l\u00edmite inferior de 2 horizontes y en la textura de 1."
  )
  expect_identical(suppressMessages(sig_suelos(2002, "perfiles"))$LIM_INF, c(20L, 999L, 40L, 30L, 999L, 50L))
  inicio <- "El n\u00famero 999 tampoco es una medici\u00f3n: est\u00e1 en "
  expect_identical(
    suelos_mensaje_999(data.frame(LIM_INF = 999, R = c(rep(999, 341), rep(0, 1814)))),
    paste0(inicio, "el l\u00edmite inferior de 2,155 horizontes y en la textura de 341.")
  )
  expect_identical(suelos_mensaje_999(data.frame(LIM_INF = c(999, 1), R = 1)), paste0(inicio, "el l\u00edmite inferior de 1 horizonte."))
  expect_identical(suelos_mensaje_999(data.frame(LIM_INF = 1, R = c(999, 999))), paste0(inicio, "la textura de 2 horizontes."))
  expect_null(suelos_mensaje_999(data.frame(LIM_INF = 1:3, R = NA_real_)))
  # La serie III no lo usa, y sus columnas se llaman de otra forma
  expect_false(any(grepl("999", mensajes_suelos(2013, "perfiles"))))
})

test_that("se avisa que la erosi\u00f3n trae vac\u00edas las columnas que la describen", {
  suelos_local()
  expect_identical(
    mensajes_suelos(2008, "erosion")[2],
    paste0(
      "En 2 de los 7 pol\u00edgonos con erosi\u00f3n, el INEGI dej\u00f3 vac\u00edas las columnas con el tipo, la forma y el grado. ",
      "Usa la clave `C_UNI_ERO`, que est\u00e1 completa: ver ?sig_suelos."
    )
  )
  erosion <- suppressMessages(sig_suelos(2008, "erosion"))
  # No se completan (R-6), y las que no son de erosion no se cuentan
  expect_identical(erosion$C_UNI_ERO[is.na(erosion$T_ERO_D)], c("HS2+HL1", "HL4", "SE", "H2O", "AH"))
  expect_identical(
    suelos_con_erosion(c("HL1", "HS3+HL1", "HC4", "EM", "ED+EM", "EO+HC1", "A", "A+HL1", "SE", "AH", "ZU", "H2O", "ZA", "PE", "N/D", NA)),
    rep(c(TRUE, FALSE), c(8, 8))
  )
  # El ejemplo de la ayuda: la hidrica de grado fuerte y extremo
  fuerte <- erosion[grepl("^H[LSC][34]", erosion$C_UNI_ERO), ]
  expect_identical(fuerte$C_UNI_ERO, c("HL4", "HC3", "HL3+HC2"))
  # Si el INEGI las completa, deja de salir
  completa <- erosion
  completa$T_ERO_D[is.na(completa$T_ERO_D)] <- "HIDRICA"
  expect_null(suelos_mensaje_erosion(completa))
  expect_null(suelos_mensaje_erosion(data.frame(C_UNI_ERO = "HL1")))
})

test_that("los avisos se escriben igual en una sesi\u00f3n con coma decimal", {
  withr::local_options(OutDec = ",")
  datos <- data.frame(PH = rep(c(0, 7), c(3359, 17355)))
  expect_no_warning(mensaje <- suelos_mensaje_ceros(datos))
  expect_match(mensaje, "3,359 de los 20,714", fixed = TRUE)
})

# Proyeccion cartografica -----------------------------------------------------------------------

test_that("a los perfiles de 1980 y a los suelos de 2002 se les asigna la proyecci\u00f3n de los metadatos", {
  suelos_local()
  antiguos <- suppressMessages(sig_suelos(1980, "perfiles"))
  expect_identical(crs_datum(sf::st_crs(antiguos)), "NAD27")
  suelos <- suppressMessages(sig_suelos(2002, "suelos"))
  expect_identical(sf::st_crs(suelos), sf::st_crs(6362))
  # Las coordenadas no cambian
  expect_equal(as.numeric(sf::st_bbox(suelos)), c(2400000, 1100000, 2480000, 1120000))
  # Leido con sf, el archivo queda sin proyeccion
  carpeta <- withr::local_tempdir()
  utils::unzip(file.path(tempdir(), "importinegi", "suelos", "suelos_2002_suelos.zip"), exdir = carpeta)
  expect_true(is.na(sf::st_crs(sf::st_read(file.path(carpeta, "suelos.shp"), quiet = TRUE))))
  # Si el INEGI agrega el .prj, se usa el suyo
  leer <- marcogeo_leer
  local_mocked_bindings(marcogeo_leer = function(...) {
    datos <- leer(...)
    sf::st_crs(datos) <- 6372
    datos
  })
  mensajes <- mensajes_suelos(2002, "suelos")
  expect_match(mensajes[length(mensajes)], "^Proyecci\u00f3n cartogr\u00e1fica de la capa: .*ITRF2008")
})

test_that("los perfiles de 1980 caen sobre los de 2002 solo despu\u00e9s de transformarlos", {
  suelos_local()
  antiguos <- suppressMessages(sig_suelos(1980, "perfiles"))[c(1, 3, 4), ]
  nuevos <- suppressMessages(sig_suelos(2002, "perfiles"))[c(1, 3, 4), ]
  # Son los mismos tres lugares. Sin transformar, quedan corridos mas de 100 metros
  distancia <- function(a, b) sqrt(rowSums((sf::st_coordinates(a) - sf::st_coordinates(b))^2))
  expect_true(all(distancia(antiguos, nuevos) > 100 & distancia(antiguos, nuevos) < 200))
  # sf no deja combinarlos sin eso
  expect_error(sf::st_distance(antiguos, nuevos), "st_crs")
  expect_true(all(distancia(sf::st_transform(antiguos, sf::st_crs(nuevos)), nuevos) < 30))
})

test_that("una capa sin proyecci\u00f3n declarada ni anotada se devuelve sin ella, con un aviso", {
  suelos_local()
  capas <- registro_paquete()$suelos_capas
  capas$proyeccion <- ""
  local_registro(suelos_capas = capas)
  mensajes <- testthat::capture_messages(suelos <- sig_suelos(2002, "suelos"))
  esperar_un_mapa(suelos)
  expect_true(is.na(sf::st_crs(suelos)))
  expect_match(
    mensajes[length(mensajes)],
    "^El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella[.]"
  )
})

test_that("los pol\u00edgonos que tocan una entidad se eligen como en los ejemplos, sin otros paquetes", {
  suelos_local()
  suelos <- suppressMessages(sig_suelos(2013, "suelos"))
  # Una "entidad" con la proyeccion de sig_mg() sobre el primer poligono
  zona <- sf::st_transform(sf::st_buffer(sf::st_centroid(sf::st_geometry(suelos)[1]), 500), 6372)
  zona <- sf::st_sf(NOMGEO = "Aguascalientes", geometry = zona)
  expect_error(suelos[zona, ], "st_crs")
  zona <- sf::st_transform(zona, sf::st_crs(suelos))
  tocan <- suelos[zona, ]
  expect_s3_class(tocan, "sf")
  expect_identical(tocan$GRUPO1, "LP")
  # Dos capas de Suelos se combinan despues de igualar su proyeccion, como dice la ayuda
  perfiles <- sf::st_transform(suppressMessages(sig_suelos(2002, "perfiles")), sf::st_crs(suelos))
  expect_identical(perfiles[suelos[1, ], ]$ID_PERFIL, c("080112-1", "080112-2", "080113-1", "080114-1", "080114-2", "080115-1"))
})
