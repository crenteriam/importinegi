# Las muestras de fixtures/dcah las genera data-raw/muestras_dcah.R.

# Mensajes de una llamada a sig_dcah(), sin el salto de linea final.
mensajes_dcah <- function(...) {
  sub("\n$", "", testthat::capture_messages(sig_dcah(...)))
}
leer_dcah <- function(...) suppressMessages(sig_dcah(...))

columnas_dcah <- c(
  "CVEGEO", "CVE_ENT", "CVE_MUN", "CVE_LOC", "CVE_ASEN", "CP", "FECHA_ACT", "INSTITUCIO", "NOM_ASEN", "TIPO"
)
proyeccion_dcah <- paste(
  "Proyecci\u00f3n cartogr\u00e1fica de la capa: C\u00f3nica Conforme de Lambert (en metros), con datum ITRF2008.",
  "Equivale a EPSG:6372."
)

# Ediciones ----------------------------------------------------------------------------

test_that("el registro tiene las ediciones, con un archivo de todo el pa\u00eds y uno por entidad", {
  ediciones <- dcah_ediciones()
  expect_identical(ediciones$year, 2023:2026)
  expect_identical(
    ediciones$titulo, paste("Delimitaci\u00f3n de colonias y otros asentamientos humanos", 2023:2026)
  )
  expect_identical(unique(ediciones$formato), "shp")
  for (year in ediciones$year) {
    archivos <- dcah_archivos(year, sprintf("%02d", 0:32))
    clave <- ediciones$clave[ediciones$year == year]
    expect_true(all(grepl(clave, archivos$ruta, fixed = TRUE)), info = year)
    # Hasta 2024, la capa de todo el pais es <clave>_s.zip; despues, ese archivo es un
    # paquete con todos los demas, y la capa es 00_integrado.zip
    nacional <- if (year < 2025) paste0(clave, "_s.zip") else "00_integrado.zip"
    expect_identical(basename(archivos$ruta[1]), nacional, info = year)
    expect_identical(substr(basename(archivos$ruta[-1]), 1, 3), sprintf("%02d_", 1:32), info = year)
    # La capa es una parte del zip, que trae ademas un catalogo en PDF
    expect_true(all(archivos$bytes_capa < archivos$bytes), info = year)
    expect_true(archivos$bytes_capa[1] > 33 * 1024^2 && archivos$bytes_capa[1] < 42 * 1024^2, info = year)
    expect_true(all(archivos$bytes_capa[-1] < 5 * 1024^2), info = year)
  }
})

test_that("bases_importinegi() lista las ediciones de la Delimitaci\u00f3n de Colonias", {
  dcah <- bases_importinegi("sig_dcah")
  expect_identical(dcah$year, 2023:2026)
  expect_identical(unique(dcah$base), "dcah")
  expect_identical(dcah$descripcion, dcah_ediciones()$titulo)
  # Una sola capa: no hay nada que elegir
  expect_true(all(is.na(dcah$tablas)))
  expect_true(all(is.na(dcah$modulo)))
  expect_identical(unique(dcah$cobertura), "nacional y por entidad")
  expect_identical(unique(dcah$formato), "shp")
  # Lo que pesa la capa de todo el pais, no el zip
  expect_equal(dcah$tamano_mb, c(33.9, 40.9, 37.5, 41))
  expect_identical(bases_importinegi("dcah"), dcah)
})

test_that("sig_dcah() exige el a\u00f1o y lista los disponibles", {
  disponibles <- "A\u00f1os disponibles en sig_dcah(): 2023, 2024, 2025, 2026."
  expect_error(sig_dcah(), paste("Falta indicar el a\u00f1o en `year` (un solo valor).", disponibles), fixed = TRUE)
  expect_error(sig_dcah(estado = "Colima"), "Falta indicar el a\u00f1o en `year`")
  expect_error(sig_dcah(c(2025, 2026)), "Falta indicar el a\u00f1o en `year` \\(un solo valor\\)")
  expect_error(sig_dcah(2022), paste("`year = 2022` no est\u00e1 disponible.", disponibles), fixed = TRUE)
  expect_error(sig_dcah("Colima", 2026), paste("`year = \"Colima\"` no es un a\u00f1o.", disponibles), fixed = TRUE)
  expect_error(sig_dcah(2025.5), "`year = 2025.5` no es un a\u00f1o.", fixed = TRUE)
})

test_that("`estado` acepta el nombre, la abreviatura o la clave, y varias entidades", {
  expect_identical(dcah_claves(), "00")
  expect_identical(dcah_claves("nacional"), "00")
  # En el orden de las claves y sin repetir
  expect_identical(dcah_claves(c("Nayarit", "ags", 6, "COLIMA")), c("01", "06", "18"))
  expect_error(sig_dcah(2026, "Guadalajara"), "No se reconoce la entidad `estado = \"Guadalajara\"`", fixed = TRUE)
  expect_error(sig_dcah(2026, 33), "33")
  expect_error(sig_dcah(2026, NA), "`estado` debe ser una o varias entidades")
  expect_error(sig_dcah(2026, c("nacional", "Colima")), "ya incluye a todas las entidades")
  expect_match(primera_descarga(sig_dcah(2026))$url, "/delimitaciones/794551207598/00_integrado[.]zip$")
  expect_match(primera_descarga(sig_dcah(2024))$url, "/delimitaciones/794551132180_s[.]zip$")
  expect_match(primera_descarga(sig_dcah(2024, "Colima"))$url, "/delimitaciones/794551132180/06_colima[.]zip$")
  # Un registro al que le falta una entidad
  archivos <- registro_paquete()$dcah_archivos
  local_registro(dcah_archivos = archivos[!(archivos$year == 2026 & archivos$entidad == "18"), ])
  expect_error(
    sig_dcah(2026, c("Colima", "Nayarit")),
    paste(
      "El registro de bases de datos no tiene el archivo de Nayarit de la edici\u00f3n 2026 de la Delimitaci\u00f3n de",
      "Colonias y otros Asentamientos Humanos."
    ),
    fixed = TRUE
  )
})

test_that("sig_dcah() pide el paquete sf despu\u00e9s de validar sus argumentos y antes de descargar", {
  local_mocked_bindings(requiere_paquete = function(paquete) stop("falta ", paquete))
  expect_error(sig_dcah(2026), "falta sf")
  expect_error(sig_dcah(2022), "no est\u00e1 disponible")
  expect_error(sig_dcah(2026, "Guadalajara"), "No se reconoce la entidad")
})

# Contenido ----------------------------------------------------------------------------------

test_that("cada edici\u00f3n dice lo mismo en la capa de todo el pa\u00eds y en las de las entidades", {
  dcah_local()
  for (year in 2023:2026) {
    nacional <- leer_dcah(year)
    entidades <- leer_dcah(year, estado = c("Nayarit", "ags", 6))
    esperar_un_mapa(nacional)
    esperar_un_mapa(entidades)
    # La capa de todo el pais de 2024 trae dos columnas mas
    extra <- if (year == 2024) c("SHAPE_LENG", "SHAPE_AREA")
    expect_identical(names(nacional), c(columnas_dcah, extra, "GEOMETRY"), info = year)
    expect_identical(names(entidades), c(columnas_dcah, "GEOMETRY"), info = year)
    expect_identical(attr(nacional, "sf_column"), "GEOMETRY", info = year)
    expect_identical(nrow(nacional), 9L, info = year)
    expect_identical(rownames(entidades), as.character(1:9), info = year)
    expect_identical(
      sf::st_drop_geometry(nacional)[columnas_dcah], sf::st_drop_geometry(entidades)[columnas_dcah], info = year
    )
    expect_identical(sf::st_coordinates(nacional), sf::st_coordinates(entidades), info = year)
    expect_identical(crs_describir(sf::st_crs(nacional))$epsg, 6372L, info = year)
    expect_identical(crs_describir(sf::st_crs(entidades))$epsg, 6372L, info = year)
    # Una direccion por archivo descargado
    expect_match(attr(nacional, "fuente"), "/geografia/delimitaciones/.*[.]zip$", info = year)
    expect_identical(
      basename(attr(entidades, "fuente")), c("01_aguascalientes.zip", "06_colima.zip", "18_nayarit.zip"), info = year
    )
  }
})

test_that("los acentos y la \u00f1 llegan bien en las cuatro ediciones", {
  # De todo el pais y por entidad, el INEGI declara la codificacion de cuatro
  # maneras: "ISO 88591" (2023 y 2024), "UTF-8", ninguna (2025 por entidad)
  dcah_local()
  for (year in 2023:2026) {
    for (estado in list(NULL, c("Aguascalientes", "Colima", "Nayarit"))) {
      capa <- leer_dcah(year, estado)
      nombres <- c(
        "El Pe\u00f1\u00f3n", "San Jos\u00e9", "Centro", "Ninguno", "Las V\u00edboras", "Las V\u00edboras",
        "Tecom\u00e1n", "Moctezuma", "Nu\u00f1ez"
      )
      if (year < 2025) nombres <- toupper(nombres)
      expect_identical(capa$NOM_ASEN, nombres, info = paste(year, length(estado)))
      expect_true(all(vapply(sf::st_drop_geometry(capa)[columnas_dcah], function(x) all(validUTF8(x)), logical(1))))
      # El tipo viene en mayusculas hasta 2025
      expect_identical(capa$TIPO[7], if (year < 2026) "SECCI\u00d3N" else "Secci\u00f3n", info = year)
    }
  }
})

test_that("conserva lo que publica el INEGI: el c\u00f3digo postal \"00000\", \"Ninguno\" y las claves", {
  dcah_local()
  for (year in 2023:2026) {
    capa <- leer_dcah(year)
    # Decision del autor (25-dic-2026): "00000" no se convierte en NA
    expect_type(capa$CP, "character")
    expect_identical(which(capa$CP == "00000"), c(2L, 4L, 6L), info = year)
    expect_false(anyNA(sf::st_drop_geometry(capa)), info = year)
    expect_identical(toupper(c(capa$NOM_ASEN[4], capa$TIPO[4])), c("NINGUNO", "NINGUNO"), info = year)
  }
  # Las claves que no coinciden quedan como vienen
  colima <- leer_dcah(2026, "Colima")
  expect_identical(colima$CVEGEO, c("0600200010010", "0600200010010", "060090001"))
  expect_identical(with(colima, paste0(CVE_ENT, CVE_MUN, CVE_LOC, CVE_ASEN))[2:3], c("0600200010011", "0600900010001"))
})

test_that("la geometr\u00eda no se corrige ni se transforma", {
  dcah_local()
  capa <- leer_dcah(2026)
  expect_s3_class(sf::st_geometry(capa), "sfc_MULTIPOLYGON")
  expect_equal(as.numeric(sf::st_bbox(capa)), c(2190000, 780000, 2461900, 1100400))
  # Un poligono con dos partes, uno con un hueco y otro cuyo borde se toca
  expect_length(sf::st_geometry(capa)[[5]], 2)
  expect_length(sf::st_geometry(capa)[[8]][[1]], 2)
  expect_identical(which(!sf::st_is_valid(capa)), 9L)
  # Como dice la ayuda
  corregida <- sf::st_make_valid(capa)
  expect_true(all(sf::st_is_valid(corregida)))
  expect_equal(as.numeric(sf::st_area(corregida)[9]), 80000)
})

test_that("la edici\u00f3n 2025 se combina con otra despu\u00e9s de st_transform()", {
  dcah_local()
  de_2025 <- leer_dcah(2025)
  de_2026 <- leer_dcah(2026)
  # sf las trata como distintas, aunque son la misma
  expect_false(sf::st_crs(de_2025) == sf::st_crs(de_2026))
  llevada <- sf::st_transform(de_2025, sf::st_crs(de_2026))
  expect_equal(sf::st_coordinates(llevada), sf::st_coordinates(de_2025), tolerance = 1e-9)
  expect_identical(nrow(rbind(llevada[columnas_dcah], de_2026[columnas_dcah])), 18L)
  # Las demas se sobreponen sin transformar
  expect_true(sf::st_crs(leer_dcah(2024)) == sf::st_crs(de_2026))
})

# Mensajes ----------------------------------------------------------------------------------

test_that("dice qu\u00e9 descarga, cu\u00e1ntos municipios trae la capa y cu\u00e1l es su proyecci\u00f3n", {
  dcah_local()
  proyecto <- "la Delimitaci\u00f3n de Colonias y otros Asentamientos Humanos de 2025: "
  cobertura <- "La delimitaci\u00f3n no cubre todos los municipios del pa\u00eds: ver ?sig_dcah."
  expect_identical(
    mensajes_dcah(2025),
    c(
      paste0("Descargando ", proyecto, "todo el pa\u00eds (38 MB) ..."),
      paste("La capa tiene 9 asentamientos de 5 municipios.", cobertura), proyeccion_dcah
    )
  )
  # Varias entidades: la suma de lo que pesan sus capas
  expect_identical(
    mensajes_dcah(2025, c("Colima", "Nayarit"))[1:2],
    c(
      paste0("Descargando ", proyecto, "Colima, Nayarit (1.6 MB) ..."),
      paste("La capa tiene 5 asentamientos de 3 municipios.", cobertura)
    )
  )
  # Lo que ya se tiene y lo que falta
  expect_identical(
    mensajes_dcah(2025, c("Aguascalientes", "Colima"))[1:2],
    c(paste0("Usando la copia local de ", proyecto, "Colima."), paste0("Descargando ", proyecto, "Aguascalientes (1.3 MB) ..."))
  )
  expect_identical(dcah_lugares(sprintf("%02d", 1:6)), marcogeo_lista_entidades(sprintf("%02d", 1:6)))
  expect_identical(dcah_lugares(sprintf("%02d", 1:32)), "32 entidades")
  # Los mensajes se pueden omitir
  expect_silent(leer_dcah(2025))
})

test_that("avisa de las claves CVEGEO que no coinciden, solo si la capa trae alguna", {
  dcah_local()
  aviso <- function(inicio, devuelve) {
    paste0(
      inicio, ", el INEGI public\u00f3 una clave `CVEGEO` que no coincide con CVE_ENT, CVE_MUN, CVE_LOC y CVE_ASEN: se ",
      devuelve, " sin corregir. Para identificar cada asentamiento, usa esas cuatro columnas juntas."
    )
  }
  expect_identical(mensajes_dcah(2026, "Colima")[3], aviso("En 2 asentamientos", "devuelven"))
  expect_identical(mensajes_dcah(2026)[3], aviso("En 2 asentamientos", "devuelven"))
  expect_length(mensajes_dcah(2026, "Nayarit"), 3)
  expect_length(mensajes_dcah(2023), 3)
  # Un solo asentamiento
  colima <- leer_dcah(2026, "Colima")
  expect_identical(dcah_mensaje_claves(colima[2, ]), aviso("En 1 asentamiento", "devuelve"))
  expect_null(dcah_mensaje_claves(colima[1, ]))
  expect_match(dcah_mensaje_cobertura(colima[1, ]), "^La capa tiene 1 asentamiento de 1 municipio[.]")
  # Los miles llevan coma, y una clave vacia no cuenta como distinta
  muchas <- colima[rep(1:3, 1000), ]
  muchas$CVEGEO[1:3] <- NA
  expect_match(dcah_mensaje_claves(muchas), "^En 1,998 asentamientos, ")
  expect_match(dcah_mensaje_cobertura(muchas), "^La capa tiene 3,000 asentamientos de 2 municipios[.]")
})

test_that("una edici\u00f3n con otras columnas se puede descargar, sin los avisos que no se pueden dar", {
  dcah_local()
  leer <- marcogeo_leer
  renombrar <- function(vieja, nueva) function(...) {
    datos <- leer(...)
    names(datos)[names(datos) == vieja] <- nueva
    datos
  }
  local({
    local_mocked_bindings(marcogeo_leer = renombrar("cve_asen", "cve_asent"))
    # Colima tiene claves que no coinciden, pero ya no se pueden comparar
    mensajes <- mensajes_dcah(2026, "Colima")
    expect_length(mensajes, 3)
    expect_match(mensajes[2], "^La capa tiene 3 asentamientos de 2 municipios[.]")
  })
  local_mocked_bindings(marcogeo_leer = renombrar("cve_mun", "municipio"))
  expect_identical(mensajes_dcah(2026, "Colima")[-1], proyeccion_dcah)
  expect_true("MUNICIPIO" %in% names(leer_dcah(2026, "Colima")))
})

test_that("si un archivo no declara su proyecci\u00f3n, lo dice", {
  dcah_local()
  leer <- marcogeo_leer
  local_mocked_bindings(marcogeo_leer = function(...) sf::st_set_crs(leer(...), NA))
  expect_identical(
    mensajes_dcah(2024, "Nayarit")[3],
    paste(
      "El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella.",
      "La secci\u00f3n \"Proyecci\u00f3n cartogr\u00e1fica\" de ?sig_dcah dice cu\u00e1l es."
    )
  )
})

# Descarga -------------------------------------------------------------------------------------

test_that("descarga solo los archivos de la capa", {
  servidor <- dcah_local()
  producto <- muestra("dcah/794551163078/06_colima.zip")
  antes <- descargas_sig(servidor)
  leer_dcah(2025, "Colima")
  despues <- descargas_sig(servidor)
  # El indice y la capa, sin el catalogo en PDF, que es casi todo el peso del zip
  expect_lte(despues$solicitudes - antes$solicitudes, 3)
  expect_lt(despues$bytes - antes$bytes, file.size(producto) / 2)
  # Lo que se conserva es la capa, sin los archivos que GDAL no lee (.sbn y .sbx)
  carpeta <- file.path(tempdir(), "importinegi", "dcah")
  expect_identical(list.files(carpeta), "dcah_2025_06.zip")
  expect_setequal(
    utils::unzip(file.path(carpeta, "dcah_2025_06.zip"), list = TRUE)$Name,
    paste0("asentamientos.", c("dbf", "prj", "shp", "shx"))
  )
  expect_length(list.files(tempdir(), pattern = "[.]tramo$"), 0)
})

test_that("lo descargado se conserva durante la sesi\u00f3n, sin confundir una edici\u00f3n con otra", {
  servidor <- dcah_local()
  primera <- leer_dcah(2023, "Colima")
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(mensajes_dcah(2023, "Colima")[1], "^Usando la copia local de .* de 2023: Colima[.]$")
  expect_identical(leer_dcah(2023, "Colima"), primera)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
  # El archivo de cada entidad se llama igual en todas las ediciones (06_colima.zip)
  expect_identical(leer_dcah(2026, "Colima")$TIPO[1], "Colonia")
  expect_identical(leer_dcah(2023, "Colima")$TIPO[1], "COLONIA")
  expect_setequal(
    list.files(file.path(tempdir(), "importinegi", "dcah")), c("dcah_2023_06.zip", "dcah_2026_06.zip")
  )
})

test_that("con importinegi.cache = TRUE, lo descargado se conserva entre sesiones", {
  servidor <- dcah_local()
  carpeta <- withr::local_tempdir()
  withr::local_options(importinegi.cache = TRUE, importinegi.cache_dir = carpeta)
  capa <- leer_dcah(2024, "Nayarit")
  expect_true(es_zip(file.path(carpeta, "dcah", "dcah_2024_18.zip")))
  # En otra sesion no hay nada en la memoria, y no hace falta el servidor
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  expect_match(mensajes_dcah(2024, "Nayarit")[1], "^Usando la copia local")
  expect_identical(leer_dcah(2024, "Nayarit"), capa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("en una llamada de varias entidades, las ya descargadas se conservan si falla otra", {
  servidor <- dcah_local()
  # El servidor de las pruebas no tiene el archivo de Jalisco
  expect_error(leer_dcah(2026, c("Colima", "Jalisco")), "El INEGI no tiene publicado el archivo .*14_jalisco[.]zip")
  expect_identical(list.files(file.path(tempdir(), "importinegi", "dcah")), "dcah_2026_06.zip")
  expect_match(mensajes_dcah(2026, "Colima")[1], "^Usando la copia local")
})

test_that("si el servidor no acepta la descarga parcial, avisa y descarga el archivo completo", {
  servidor <- dcah_local()
  por_partes <- leer_dcah(2025, "Colima")
  unlink(file.path(tempdir(), "importinegi", "dcah"), recursive = TRUE)
  memoria_borrar()
  atender_rango(servidor, FALSE)
  mensajes <- testthat::capture_messages(completa <- sig_dcah(2025, "Colima"))
  # Con el tamaño del zip, que no es el de la capa
  expect_match(
    mensajes[2],
    paste0(
      "El servidor del INEGI no acept\u00f3 la descarga parcial de 06_colima.zip: se descarga el archivo completo (",
      tamano_texto(dcah_archivos(2025, "06")$bytes), ")"
    ),
    fixed = TRUE
  )
  expect_identical(completa, por_partes)
  # El archivo completo lleva el año, y sirve si hay que armar otra vez la capa
  carpeta <- file.path(tempdir(), "importinegi", "dcah")
  expect_setequal(list.files(carpeta), c("2025_06_colima.zip", "dcah_2025_06.zip"))
  unlink(file.path(carpeta, "dcah_2025_06.zip"))
  memoria_borrar()
  antes <- descargas_sig(servidor)$solicitudes
  expect_identical(leer_dcah(2025, "Colima"), completa)
  expect_identical(descargas_sig(servidor)$solicitudes, antes)
})

test_that("un archivo sin la capa, o con la capa incompleta, se reporta", {
  servidor <- dcah_local()
  forma <- "06_colima.zip no tiene la estructura esperada: no contiene completa la capa \"06as\"."
  local({
    local_mocked_bindings(usyv_archivos_capa = function(...) NULL)
    expect_error(leer_dcah(2026, "Colima"), forma, fixed = TRUE)
  })
  archivos <- usyv_archivos_capa
  local_mocked_bindings(usyv_archivos_capa = function(indice, archivo) {
    partes <- archivos(indice, archivo)
    partes[partes$extension != "shx", ]
  })
  expect_error(leer_dcah(2026, "Colima"), forma, fixed = TRUE)
  expect_length(list.files(file.path(tempdir(), "importinegi", "dcah")), 0)
})

test_that("una copia da\u00f1ada no se conserva", {
  servidor <- dcah_local()
  leer_dcah(2026, "Colima")
  copia <- file.path(tempdir(), "importinegi", "dcah", "dcah_2026_06.zip")
  # Se trunca el DBF dentro de la copia: el zip sigue siendo valido, pero su
  # contenido no se puede extraer completo
  fuente <- zip_fuente_local(muestra("dcah/794551207598/06_colima.zip"))
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), "06as")
  partes$comprimido[partes$extension == "dbf"] <- partes$comprimido[partes$extension == "dbf"] - 30
  zip_fuente_empacar(fuente, partes, paste0("asentamientos.", partes$extension), copia)
  expect_error(
    leer_dcah(2026, "Colima"), "La capa de Colima de 2026 lleg\u00f3 incompleta o da\u00f1ada \\(.*\\)[.] Intenta de nuevo[.]"
  )
  expect_false(file.exists(copia))
  # La siguiente llamada la descarga otra vez
  expect_match(mensajes_dcah(2026, "Colima")[1], "^Descargando la Delimitaci\u00f3n")
})
