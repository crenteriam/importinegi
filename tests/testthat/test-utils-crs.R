# Coordenadas de una capa: datum, proyeccion cartografica, codigo EPSG
# equivalente y texto del mensaje. Los textos de los .prj son los de archivos
# reales del INEGI.

# Sistema de coordenadas de un shapefile con ese .prj, como lo lee sf.
crs_de_prj <- function(texto, entorno = parent.frame()) {
  carpeta <- withr::local_tempdir(.local_envir = entorno)
  punto <- sf::st_sf(a = 1L, geometry = sf::st_sfc(sf::st_point(c(-102, 20))))
  base <- file.path(carpeta, "capa")
  suppressMessages(suppressWarnings(sf::st_write(punto, paste0(base, ".shp"), quiet = TRUE)))
  cat(texto, file = paste0(base, ".prj"))
  sf::st_crs(sf::st_read(paste0(base, ".shp"), quiet = TRUE))
}

ccl_inegi <- function(nombre, geograficas, datum) {
  paste0(
    'PROJCS["', nombre, '",GEOGCS["', geograficas, '",DATUM["', datum, '",',
    'SPHEROID["GRS_1980",6378137.0,298.257222101]],PRIMEM["Greenwich",0.0],',
    'UNIT["Degree",0.0174532925199433]],PROJECTION["Lambert_Conformal_Conic"],',
    'PARAMETER["False_Easting",2500000.0],PARAMETER["False_Northing",0.0],',
    'PARAMETER["Central_Meridian",-102.0],PARAMETER["Standard_Parallel_1",17.5],',
    'PARAMETER["Standard_Parallel_2",29.5],PARAMETER["Latitude_Of_Origin",12.0],UNIT["Meter",1.0]]'
  )
}
geograficas_inegi <- function(nombre, datum, final = "") {
  paste0(
    'GEOGCS["', nombre, '",DATUM["', datum, '",SPHEROID["GRS_1980",6378137.0,298.257222101]],',
    'PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]', final, "]"
  )
}

mensaje_ccl <- function(datum, epsg) {
  paste0(
    "Proyecci\u00f3n cartogr\u00e1fica de la capa: C\u00f3nica Conforme de Lambert (en metros), con datum ", datum,
    ". Equivale a EPSG:", epsg, "."
  )
}
mensaje_geograficas <- function(datum, epsg) {
  paste0(
    "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas (longitud y latitud, en grados), con datum ",
    datum,
    ". Equivale a EPSG:", epsg, "."
  )
}

test_that("crs_datum() reconoce los datum del INEGI, escritos de cualquier manera", {
  skip_if_not_installed("sf")
  datum <- function(nombre) {
    crs_datum(list(wkt = paste0('GEOGCRS["x",DATUM["', nombre, '",ELLIPSOID["GRS 1980",6378137,298.257222101]]]')))
  }
  for (nombre in c(
    "D_ITRF_2008", "D_Mexico_ITRF2008", "Mexico ITRF2008", "International Terrestrial Reference Frame 2008",
    "International_Terrestrial_Reference_Frame_2008"
  )) {
    expect_identical(datum(nombre), "ITRF2008", info = nombre)
  }
  for (nombre in c(
    "D_ITRF_1992", "ITRF92", "Mexico ITRF92", "Mexico_ITRF92", "International Terrestrial Reference Frame 1992"
  )) {
    expect_identical(datum(nombre), "ITRF92", info = nombre)
  }
  for (nombre in c("D_WGS_1984", "WGS_1984", "WGS84", "World Geodetic System 1984")) {
    expect_identical(datum(nombre), "WGS 84", info = nombre)
  }
  # El de los perfiles de la serie I de Suelos
  for (nombre in c("D_North_American_1927", "North_American_Datum_1927", "North American Datum 1927", "NAD27")) {
    expect_identical(datum(nombre), "NAD27", info = nombre)
  }
  # El conjunto de realizaciones del WGS 84, como lo escribe PROJ
  expect_identical(
    crs_datum(list(wkt = 'GEOGCRS["WGS 84",ENSEMBLE["World Geodetic System 1984 ensemble",MEMBER["x"]]]')),
    "WGS 84"
  )
  # Otro datum queda con el nombre que declara el archivo; otros marcos ITRF
  # no se confunden con los dos del INEGI
  expect_identical(datum("North American Datum 1983"), "North American Datum 1983")
  expect_identical(datum("International Terrestrial Reference Frame 2014"), "International Terrestrial Reference Frame 2014")
  expect_identical(datum("ITRF2000"), "ITRF2000")
  # Un datum desconocido es un datum que no se declara
  for (nombre in c(
    "D_unknown", "unknown", "Unknown based on GRS 1980 ellipsoid", "Not_specified_based_on_GRS_1980_ellipsoid", "unnamed"
  )) {
    expect_identical(datum(nombre), NA_character_, info = nombre)
  }
  # Sin datum
  expect_identical(crs_datum(list(wkt = NA_character_)), NA_character_)
  expect_identical(crs_datum(list(wkt = 'ENGCRS["x",EDATUM["y"]]')), NA_character_)
})

test_that("crs_es_ccl_inegi() exige los parametros de la proyeccion del INEGI", {
  parametros <- function(texto) crs_parametros(list(proj4string = texto))
  inegi <- "+proj=lcc +lat_0=12 +lon_0=-102 +lat_1=17.5 +lat_2=29.5 +x_0=2500000 +y_0=0 +ellps=GRS80 +units=m +no_defs"
  expect_true(crs_es_ccl_inegi(parametros(inegi)))
  # Con el termino que GDAL agrega a las escrituras que reconoce, y con los
  # paralelos en el otro orden
  expect_true(crs_es_ccl_inegi(parametros(sub("+units", "+towgs84=0,0,0,0,0,0,0 +units", inegi, fixed = TRUE))))
  expect_true(crs_es_ccl_inegi(parametros(sub("+lat_1=17.5 +lat_2=29.5", "+lat_1=29.5 +lat_2=17.5", inegi, fixed = TRUE))))
  # Otra conica conforme de Lambert, otra proyeccion y coordenadas geograficas
  expect_false(crs_es_ccl_inegi(parametros(sub("+lon_0=-102", "+lon_0=-100", inegi, fixed = TRUE))))
  expect_false(crs_es_ccl_inegi(parametros(sub("+x_0=2500000", "+x_0=0", inegi, fixed = TRUE))))
  expect_false(crs_es_ccl_inegi(parametros(sub("+units=m", "+units=ft", inegi, fixed = TRUE))))
  expect_false(crs_es_ccl_inegi(parametros("+proj=utm +zone=14 +datum=WGS84 +units=m +no_defs")))
  expect_false(crs_es_ccl_inegi(parametros("+proj=longlat +ellps=GRS80 +no_defs")))
  expect_false(crs_es_ccl_inegi(parametros("+proj=lcc +lat_0=12 +lon_0=-102 +units=m")))
  expect_false(crs_es_ccl_inegi(parametros(NA_character_)))
  expect_identical(parametros(inegi)$lat_1, "17.5")
  expect_identical(parametros(inegi)$no_defs, "")
})

test_that("el mensaje describe las proyecciones del Marco Geoestadistico con los .prj del INEGI", {
  skip_if_not_installed("sf")
  # Dos escrituras de la misma proyeccion: sf solo reconoce el codigo de una
  primera <- crs_de_prj(ccl_inegi("MEXICO_ITRF_2008_LCC", "GCS_ITRF_2008", "D_ITRF_2008"))
  segunda <- crs_de_prj(ccl_inegi("Mexico_ITRF2008_LCC", "GCS_Mexico_ITRF2008", "D_Mexico_ITRF2008"))
  expect_identical(crs_mensaje(primera), mensaje_ccl("ITRF2008", 6372))
  expect_identical(crs_mensaje(segunda), mensaje_ccl("ITRF2008", 6372))
  # Mismos parametros con datum ITRF92: otro codigo
  itrf92 <- crs_de_prj(ccl_inegi("North_America_Lambert_Conformal_Conic", "ITRF92", "D_ITRF_1992"))
  expect_identical(crs_mensaje(itrf92), mensaje_ccl("ITRF92", 6362))
  expect_identical(crs_describir(itrf92)$epsg, 6362L)
  # 2014, en coordenadas geograficas. GDAL puede identificar esta escritura
  # como el ITRF92 global (EPSG:8992): el mensaje da el codigo del INEGI.
  geograficas <- crs_de_prj(geograficas_inegi("ITRF_1992", "D_ITRF_1992"))
  expect_identical(crs_mensaje(geograficas), mensaje_geograficas("ITRF92", 4483))
})

test_that("el mensaje describe las proyecciones de Uso del Suelo y Vegetaci\u00f3n", {
  skip_if_not_installed("sf")
  albers <- function(nombre, geograficas, datum) {
    sub("Lambert_Conformal_Conic", "Albers", ccl_inegi(nombre, geograficas, datum), fixed = TRUE)
  }
  tipo <- "C\u00f3nica Equivalente de Albers (en metros)"
  # Serie VIII
  de_2023 <- crs_de_prj(albers("Albers_Equal_Area_ITRF92", "GCS_ITRF_1992", "D_ITRF_1992"))
  expect_identical(crs_mensaje(de_2023), paste0("Proyecci\u00f3n cartogr\u00e1fica de la capa: ", tipo, ", con datum ITRF92."))
  expect_identical(crs_describir(de_2023), list(geografica = FALSE, tipo = tipo, datum = "ITRF92", epsg = NA_integer_))
  # Serie VII: el archivo no declara el datum
  de_2018 <- crs_de_prj(albers("Albers_Conic_Equal_Area", "GCS_GRS_1980_IUGG_1980", "D_unknown"))
  expect_identical(
    crs_mensaje(de_2018), paste0("Proyecci\u00f3n cartogr\u00e1fica de la capa: ", tipo, "; el archivo no declara el datum.")
  )
  # Series III a VI: Lambert con ITRF92, tambien con los parametros en minusculas
  de_2002 <- ccl_inegi("ITRF_1992_Lambert_Conformal_Conic", "GCS_ITRF_1992", "D_ITRF_1992")
  en_minusculas <- de_2002
  for (parametro in c("False_Easting", "False_Northing", "Central_Meridian", "Standard_Parallel_1", "Standard_Parallel_2", "Latitude_Of_Origin")) {
    en_minusculas <- sub(parametro, tolower(parametro), en_minusculas, fixed = TRUE)
  }
  expect_false(identical(en_minusculas, de_2002))
  expect_identical(crs_mensaje(crs_de_prj(de_2002)), mensaje_ccl("ITRF92", 6362))
  expect_identical(crs_mensaje(crs_de_prj(en_minusculas)), mensaje_ccl("ITRF92", 6362))
  # Otra proyeccion de Albers tambien se nombra; en pies no
  expect_identical(crs_describir(sf::st_crs("+proj=aea +lat_1=20 +lat_2=60 +lat_0=40 +lon_0=-96 +datum=WGS84"))$tipo, tipo)
  expect_false(crs_es_albers(crs_parametros(list(proj4string = "+proj=aea +lat_1=20 +lat_2=60 +units=us-ft"))))
})

test_that("crs_texto_proj() lee un .prj escrito como texto de PROJ", {
  skip_if_not_installed("sf")
  prj <- withr::local_tempfile(fileext = ".prj")
  leer <- function(texto) {
    if (is.raw(texto)) writeBin(texto, prj) else cat(texto, file = prj)
    crs_texto_proj(prj)
  }
  # Series I y II de Uso del Suelo y Vegetacion: sf no reconoce ese .prj
  texto <- "+proj=lcc +ellps=GRS80 +lat_0=12 +lon_0=-102 +lat_1=17.5 +lat_2=29.5 +x_0=2500000"
  expect_true(is.na(crs_de_prj(texto)))
  crs <- leer(texto)
  expect_s3_class(crs, "crs")
  expect_true(crs_es_ccl_inegi(crs_parametros(crs)))
  expect_identical(crs_describir(crs)$datum, NA_character_)
  # Con saltos de linea o espacios de mas
  expect_identical(leer(paste0("  ", gsub(" ", "\r\n", texto), " \r\n")), crs)
  # Lo que no es un texto de PROJ no se interpreta
  expect_null(leer(ccl_inegi("ITRF_1992_Lambert_Conformal_Conic", "GCS_ITRF_1992", "D_ITRF_1992")))
  expect_null(leer(""))
  expect_null(leer("proj=lcc lat_0=12"))
  expect_null(leer("+proj=lcc; otra cosa"))
  expect_null(leer("+proj=noexiste +lat_0=12"))
  expect_null(leer(c(charToRaw(texto), as.raw(0xf3))))
  expect_null(leer(c(charToRaw(texto), as.raw(0))))
  expect_null(crs_texto_proj(file.path(tempdir(), "no_existe.prj")))
})

test_that("el mensaje describe las tres escrituras de la Red Nacional de Caminos", {
  skip_if_not_installed("sf")
  # De 2014 a 2019: nombre propio del INEGI, con un salto de linea al final
  de_2014 <- crs_de_prj(geograficas_inegi("MEXICO_ITRF_2008", "D_ITRF_2008", ',AUTHORITY["INEGI",200008]]\r\n'))
  # De 2020 a 2024: el nombre del sistema EPSG:6365
  de_2020 <- crs_de_prj(geograficas_inegi("GCS_Mexico_ITRF2008", "D_Mexico_ITRF2008"))
  # 2025: el codigo, en el GeoPackage
  de_2025 <- sf::st_crs(6365)
  for (crs in list(de_2014, de_2020, de_2025)) {
    expect_identical(crs_mensaje(crs), mensaje_geograficas("ITRF2008", 6365))
    expect_identical(crs_describir(crs)$datum, "ITRF2008")
  }
})

test_that("el mensaje reconoce los sistemas del INEGI por su codigo EPSG", {
  skip_if_not_installed("sf")
  expect_identical(crs_mensaje(sf::st_crs(6372)), mensaje_ccl("ITRF2008", 6372))
  expect_identical(crs_mensaje(sf::st_crs(6362)), mensaje_ccl("ITRF92", 6362))
  expect_identical(crs_mensaje(sf::st_crs(4483)), mensaje_geograficas("ITRF92", 4483))
  # Frentes de manzana de 2024
  expect_identical(crs_mensaje(sf::st_crs(4326)), mensaje_geograficas("WGS 84", 4326))
  # Tambien recibe una capa
  capa <- sf::st_sf(a = 1L, geometry = sf::st_sfc(sf::st_point(c(2500000, 1000000)), crs = 6372))
  expect_identical(crs_mensaje(capa), mensaje_ccl("ITRF2008", 6372))
})

test_that("la proyeccion UTM se nombra en espa\u00f1ol, con su zona", {
  skip_if_not_installed("sf")
  # Las cartas de sig_geol()
  mensaje <- function(epsg) crs_mensaje(sf::st_crs(epsg))
  esperado <- function(zona, datum, epsg) {
    paste0(
      "Proyecci\u00f3n cartogr\u00e1fica de la capa: Universal Transversa de Mercator (UTM), zona ", zona, " (en metros), con datum ",
      datum, ". Equivale a EPSG:", epsg, "."
    )
  }
  expect_identical(mensaje(26714), esperado(14, "NAD27", 26714))
  expect_identical(mensaje(26711), esperado(11, "NAD27", 26711))
  expect_identical(mensaje(32614), esperado(14, "WGS 84", 32614))
  expect_false(crs_describir(sf::st_crs(26714))$geografica)
  zona <- function(epsg) crs_zona_utm(crs_parametros(sf::st_crs(epsg)))
  expect_identical(zona(26716), 16L)
  expect_identical(zona(6372), NA_integer_)
  expect_identical(zona(4326), NA_integer_)
  # En otra unidad no es la que describe el mensaje
  expect_identical(crs_zona_utm(list(proj = "utm", zone = "14", units = "us-ft")), NA_integer_)
  expect_identical(crs_zona_utm(list()), NA_integer_)
})

test_that("un sistema ajeno al INEGI se describe con lo que declara el archivo", {
  skip_if_not_installed("sf")
  # Proyeccion distinta: el nombre que declara y el codigo que reconoce sf
  mercator <- crs_mensaje(sf::st_crs(3857))
  expect_match(mercator, "^Proyecci\u00f3n cartogr\u00e1fica de la capa: WGS 84 / Pseudo-Mercator, con datum WGS 84[.]")
  expect_identical(crs_describir(sf::st_crs(3857))$tipo, "WGS 84 / Pseudo-Mercator")
  expect_false(crs_describir(sf::st_crs(3857))$geografica)
  expect_match(mercator, "Equivale a EPSG:3857[.]$")
  # Datum distinto en coordenadas geograficas
  nad83 <- crs_mensaje(sf::st_crs(4269))
  expect_match(
    nad83,
    "^La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas \\(longitud y latitud, en grados\\), con datum North American Datum 1983[.]"
  )
  expect_true(crs_describir(sf::st_crs(4269))$geografica)
  expect_identical(crs_describir(sf::st_crs(4269))$tipo, NA_character_)
  expect_match(nad83, "Equivale a EPSG:4269[.]$")
  # Los parametros del INEGI con otro datum no reciben un codigo del INEGI
  otra <- sf::st_crs("+proj=lcc +lat_0=12 +lon_0=-102 +lat_1=17.5 +lat_2=29.5 +x_0=2500000 +y_0=0 +datum=WGS84 +units=m +no_defs")
  expect_identical(crs_describir(otra)$tipo, "C\u00f3nica Conforme de Lambert (en metros)")
  expect_identical(crs_describir(otra)$datum, "WGS 84")
  expect_false(crs_describir(otra)$epsg %in% c(6372L, 6362L))
  # Sin coordenadas declaradas no hay descripcion
  expect_null(crs_mensaje(sf::st_crs(NA)))
  expect_null(crs_mensaje(sf::st_sf(a = 1L, geometry = sf::st_sfc(sf::st_point(c(0, 0))))))
})

# Nombre de la columna de geometria (regla C-2) ---------------------------------------

test_that("nombrar_geometria() llama GEOMETRY a la columna de geometria y no cambia nada mas", {
  testthat::skip_if_not_installed("sf")
  puntos <- sf::st_sfc(sf::st_point(c(-102, 20)), sf::st_point(c(-99, 19)), crs = 6365)
  capa <- sf::st_sf(CVE_ENT = c("01", "09"), NOMGEO = c("a", "b"), geometry = puntos, stringsAsFactors = FALSE)
  attr(capa, "fuente") <- "https://ejemplo/capa.zip"
  nombrada <- nombrar_geometria(capa)
  expect_s3_class(nombrada, "sf")
  expect_identical(names(nombrada), c("CVE_ENT", "NOMGEO", "GEOMETRY"))
  expect_identical(attr(nombrada, "sf_column"), "GEOMETRY")
  # Las geometrias, la proyeccion, los atributos y la fuente quedan igual
  expect_identical(sf::st_geometry(nombrada), sf::st_geometry(capa))
  expect_identical(sf::st_crs(nombrada), sf::st_crs(capa))
  expect_identical(sf::st_drop_geometry(nombrada), sf::st_drop_geometry(capa))
  expect_identical(attr(nombrada, "fuente"), "https://ejemplo/capa.zip")
  # La capa sigue sirviendo con sf: se transforma, se filtra y se une
  expect_identical(attr(sf::st_transform(nombrada, 4326), "sf_column"), "GEOMETRY")
  expect_identical(nrow(nombrada[nombrada$CVE_ENT == "09", ]), 1L)
  expect_identical(names(rbind(nombrada, nombrada)), names(nombrada))
  expect_identical(nrow(rbind(nombrada, nombrada)), 4L)
  # La geometria del GeoPackage, que sf llama "geom", queda con el mismo nombre
  gpkg <- sf::st_sf(ID = 1:2, geom = puntos)
  expect_identical(names(nombrar_geometria(gpkg)), c("ID", "GEOMETRY"))
  # Ya nombrada, o si otra columna ya se llama asi, no cambia
  expect_identical(nombrar_geometria(nombrada), nombrada)
  ocupada <- sf::st_sf(GEOMETRY = c("x", "y"), geometry = puntos, stringsAsFactors = FALSE)
  expect_identical(nombrar_geometria(ocupada), ocupada)
  # Una tabla sin geometria se devuelve como llega
  tabla <- data.frame(ID_PLAZA = 1:2)
  expect_identical(nombrar_geometria(tabla), tabla)
})

# Nombres de las columnas en mayusculas (regla C-2) -------------------------------------

test_that("nombres_en_mayusculas() cambia los nombres de las columnas y no la geometria ni los datos", {
  testthat::skip_if_not_installed("sf")
  puntos <- sf::st_sfc(sf::st_point(c(2500000, 1000000)), sf::st_point(c(2600000, 1100000)), crs = 6362)
  capa <- sf::st_sf(cve_union = c("BP", "TA"), Tip_Ecov = c("a", "b"), DESC_ = 1:2, geometry = puntos, stringsAsFactors = FALSE)
  attr(capa, "fuente") <- "https://ejemplo/capa.zip"
  nueva <- nombres_en_mayusculas(capa)
  expect_s3_class(nueva, "sf")
  # La columna de geometria la nombra nombrar_geometria()
  expect_identical(names(nueva), c("CVE_UNION", "TIP_ECOV", "DESC_", "geometry"))
  expect_identical(attr(nueva, "sf_column"), "geometry")
  expect_identical(names(nombrar_geometria(nueva)), c("CVE_UNION", "TIP_ECOV", "DESC_", "GEOMETRY"))
  expect_identical(names(attr(nueva, "agr")), c("CVE_UNION", "TIP_ECOV", "DESC_"))
  expect_identical(sf::st_geometry(nueva), sf::st_geometry(capa))
  expect_identical(nueva$CVE_UNION, capa$cve_union)
  expect_identical(attr(nueva, "fuente"), attr(capa, "fuente"))
  # La capa sigue sirviendo con sf
  expect_identical(names(nueva["TIP_ECOV"]), c("TIP_ECOV", "geometry"))
  expect_identical(nrow(sf::st_transform(nueva, 4326)[1, ]), 1L)
  # Con los nombres ya en mayusculas no cambia nada; una tabla tambien se acepta
  expect_identical(nombres_en_mayusculas(nueva), nueva)
  expect_identical(names(nombres_en_mayusculas(data.frame(a = 1, B = 2))), c("A", "B"))
  # Dos columnas que solo se distinguian por las mayusculas no se confunden
  expect_identical(names(nombres_en_mayusculas(data.frame(clave = 1, CLAVE = 2))), c("CLAVE", "CLAVE.1"))
})

test_that("poner_nombres() cambia tambien los nombres que sf guarda aparte", {
  testthat::skip_if_not_installed("sf")
  punto <- sf::st_sfc(sf::st_point(c(2500000, 1000000)), crs = 6362)
  capa <- sf::st_sf(a = 1, b = "x", geometry = punto, stringsAsFactors = FALSE)
  attr(capa, "agr")[["b"]] <- "constant"
  nueva <- poner_nombres(capa, c("SODIO", "NA", "geometry"))
  expect_identical(names(nueva), c("SODIO", "NA", "geometry"))
  expect_identical(names(attr(nueva, "agr")), c("SODIO", "NA"))
  expect_identical(as.character(attr(nueva, "agr")), c(NA, "constant"))
  expect_identical(sf::st_geometry(nueva), sf::st_geometry(capa))
  # Una tabla, con el metodo de siempre
  expect_identical(poner_nombres(data.frame(a = 1:2), "B"), data.frame(B = 1:2))
  # El metodo unico para el texto la usa: un nombre en Latin-1 queda igual en los dos
  crudo <- "RA\xcdCES"
  capa <- poner_nombres(capa, c(crudo, "b", "geometry"))
  ordenada <- texto_ordenar(capa, declarada = "latin1")
  expect_identical(names(ordenada)[1], "RA\u00cdCES")
  expect_identical(names(attr(ordenada, "agr")), c("RA\u00cdCES", "b"))
})
