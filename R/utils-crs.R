# Utilidades internas: proyeccion cartografica de una capa ----------------------
#
# sig_mg() y sig_rnc() devuelven cada capa con las coordenadas que declara su
# archivo, sin transformarlas, y al terminar las describen en un mensaje: la
# proyeccion cartografica o, si la capa no tiene, que sus coordenadas son
# geograficas; el datum, y el codigo EPSG equivalente.
#
# La descripcion sale de lo que declara el archivo, no de una tabla por
# edicion. El codigo EPSG no se toma del que reconozca sf: el INEGI escribe un
# mismo sistema de varias maneras, y GDAL y PROJ identifican cada escritura de
# forma distinta, segun su version. Con GDAL 3.8, por ejemplo:
#
#   * "GCS_Mexico_ITRF2008" se reconoce como EPSG:6365;
#   * "MEXICO_ITRF_2008", que describe las mismas coordenadas, no se reconoce;
#   * "ITRF_1992" se reconoce como EPSG:8992, el ITRF92 global, y no como
#     EPSG:4483, el ITRF92 de Mexico.
#
# Por eso el codigo se decide aqui: es el del sistema del INEGI que tiene el
# mismo tipo de coordenadas, los mismos parametros y el mismo datum. Los
# parametros solos no bastan, porque los sistemas con datum ITRF92 y con datum
# ITRF2008 tienen los mismos.

# Datum de un sistema de coordenadas. Devuelve "ITRF2008", "ITRF92" o "WGS 84"
# cuando el archivo declara uno de los tres que usa el INEGI, escrito de
# cualquier manera ("D_ITRF_2008", "Mexico ITRF2008", "International
# Terrestrial Reference Frame 2008"...); si declara otro, su nombre tal cual, y
# NA si no declara ninguno.
crs_datum <- function(crs) {
  wkt <- crs$wkt
  if (is.null(wkt) || is.na(wkt)) {
    return(NA_character_)
  }
  # El datum geodesico: no el de un sistema local ("EDATUM") ni el vertical
  hallado <- regmatches(wkt, regexpr("(?<![A-Z])(DATUM|ENSEMBLE)\\[\"[^\"]+\"", wkt, perl = TRUE))
  if (length(hallado) == 0) {
    return(NA_character_)
  }
  nombre <- sub("\"$", "", sub("^[A-Z]+\\[\"", "", hallado))
  clave <- normalizar_texto(nombre)
  es_itrf <- grepl("itrf|international terrestrial reference frame", clave)
  if (es_itrf && grepl("2008", clave, fixed = TRUE)) {
    return("ITRF2008")
  }
  if (es_itrf && grepl("(^|[^0-9])(19)?92([^0-9]|$)", clave)) {
    return("ITRF92")
  }
  if (grepl("wgs ?(19)?84|world geodetic system 1984", clave)) {
    return("WGS 84")
  }
  nombre
}

# Parametros de un sistema de coordenadas, de su cadena de PROJ: una lista con
# un elemento por parametro ("+lat_0=12" queda como lat_0 = "12").
crs_parametros <- function(crs) {
  texto <- crs$proj4string
  if (is.null(texto) || is.na(texto)) {
    return(list())
  }
  partes <- sub("^[+]", "", strsplit(trimws(texto), " +")[[1]])
  valores <- ifelse(grepl("=", partes, fixed = TRUE), sub("^[^=]*=", "", partes), "")
  stats::setNames(as.list(valores), sub("=.*$", "", partes))
}

# Indica si los parametros son los de la proyeccion Conica Conforme de Lambert
# que usa el INEGI: meridiano central a 102 grados oeste, latitud de origen a 12
# grados norte, paralelos estandar a 17.5 y 29.5 grados norte, falso este de
# 2 500 000 metros y falso norte de 0.
crs_es_ccl_inegi <- function(parametros) {
  if (!identical(parametros$proj, "lcc") || !identical(parametros$units %||% "m", "m")) {
    return(FALSE)
  }
  numero <- function(nombre) suppressWarnings(as.numeric(parametros[[nombre]] %||% NA))
  valores <- c(
    numero("lat_0"), numero("lon_0"), sort(c(numero("lat_1"), numero("lat_2")), na.last = TRUE),
    numero("x_0"), numero("y_0")
  )
  !anyNA(valores) && all(abs(valores - c(12, -102, 17.5, 29.5, 2500000, 0)) < 1e-6)
}

# Describe las coordenadas de una capa: `geografica` (TRUE si no tiene
# proyeccion cartografica), `tipo` (el nombre de la proyeccion, o NA si es
# geografica), `datum` y `epsg`, el codigo EPSG equivalente, o NA si no es una
# de las declaraciones del INEGI y sf tampoco reconoce ninguna.
crs_describir <- function(crs) {
  datum <- crs_datum(crs)
  conocido <- if (is.na(datum)) "" else datum
  geografica <- isTRUE(sf::st_is_longlat(crs))
  if (geografica) {
    tipo <- NA_character_
    epsg <- switch(conocido, "ITRF2008" = 6365L, "ITRF92" = 4483L, "WGS 84" = 4326L, NA_integer_)
  } else if (crs_es_ccl_inegi(crs_parametros(crs))) {
    tipo <- "C\u00f3nica Conforme de Lambert (en metros)"
    epsg <- switch(conocido, "ITRF2008" = 6372L, "ITRF92" = 6362L, NA_integer_)
  } else {
    nombre <- crs$Name
    tipo <- if (!is.null(nombre) && !is.na(nombre)) nombre else "sin nombre"
    epsg <- NA_integer_
  }
  if (is.na(epsg)) {
    reconocido <- crs$epsg
    if (!is.null(reconocido) && !is.na(reconocido)) {
      epsg <- as.integer(reconocido)
    }
  }
  list(geografica = geografica, tipo = tipo, datum = datum, epsg = epsg)
}

# Texto del mensaje que describe la proyeccion cartografica de una capa o, si
# no tiene, sus coordenadas geograficas. NULL si la capa no declara nada.
crs_mensaje <- function(datos) {
  crs <- sf::st_crs(datos)
  if (is.na(crs)) {
    return(NULL)
  }
  descripcion <- crs_describir(crs)
  paste0(
    if (descripcion$geografica) {
      paste0(
        "La capa no tiene proyecci\u00f3n cartogr\u00e1fica: sus coordenadas son geogr\u00e1ficas ",
        "(longitud y latitud, en grados)"
      )
    } else {
      paste0("Proyecci\u00f3n cartogr\u00e1fica de la capa: ", descripcion$tipo)
    },
    if (!is.na(descripcion$datum)) paste0(", con datum ", descripcion$datum), ".",
    if (!is.na(descripcion$epsg)) paste0(" Equivale a EPSG:", descripcion$epsg, ".")
  )
}

# Nombre de la columna de geometria ---------------------------------------------------

# Deja la columna de geometria de una capa con el nombre "GEOMETRY", en
# mayusculas como las demas columnas, que el INEGI publica asi en todas las
# capas del Marco Geoestadistico y de la Red Nacional de Caminos. El INEGI no
# le da nombre a esa columna: se lo pone sf al leer el archivo ("geometry" en
# los shapefile y "geom" en el GeoPackage de la Red Nacional de Caminos de
# 2025). Solo cambia el nombre: las geometrias y las demas columnas quedan
# igual. Si la capa ya tiene otra columna con ese nombre, no se renombra. Un
# objeto que no es de clase sf se devuelve como llega.
nombrar_geometria <- function(datos, nombre = "GEOMETRY") {
  if (!inherits(datos, "sf")) {
    return(datos)
  }
  actual <- attr(datos, "sf_column")
  if (is.null(actual) || identical(actual, nombre) || nombre %in% names(datos)) {
    return(datos)
  }
  # Se cambian juntos el nombre de la columna y el atributo que dice cual es
  # la geometria, sin pasar por los metodos de sf, que cambian con su version
  atributos <- attributes(datos)
  atributos$names[atributos$names == actual] <- nombre
  atributos$sf_column <- nombre
  attributes(datos) <- atributos
  datos
}
