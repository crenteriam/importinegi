#' Directorio Estadístico Nacional de Unidades Económicas (DENUE), capa
#'
#' Descarga los establecimientos del Directorio Estadístico Nacional de Unidades Económicas (DENUE) del INEGI, desde 2010, por entidad federativa y actividad económica, y los devuelve como una capa de puntos de clase \code{sf}.
#'
#' Cada punto es un establecimiento, con su nombre, su actividad económica, su estrato de personal ocupado, su domicilio y sus datos de contacto. La función tiene los mismos argumentos que \code{\link{denue_tablas}} y devuelve los mismos establecimientos con las mismas columnas, más la geometría. La ayuda de esa función describe el directorio y su clasificador de actividades.
#'
#' El INEGI publica el directorio completo una o dos veces al año, desde julio de 2010; no hay edición de 2014. \code{bases_importinegi("denue_mapas")} lista las ediciones, con su mes, su clasificador de actividades y su tamaño. La edición de julio de 2013 no está incluida: trae menos columnas y su archivo de la Ciudad de México está incompleto. La función descarga la de octubre de ese año, que tiene el mismo total de establecimientos.
#'
#' La función toma la dirección de cada archivo del registro de bases de datos del paquete, que se actualiza en línea, descarga los archivos en una carpeta temporal y los lee en formato SHP. El INEGI publica cada edición por entidad y, desde 2015, también por actividad para todo el país: cuando se indica \code{actividad}, la función descarga lo que pese menos. El Estado de México, desde marzo de 2018, y las actividades 72 y 81, desde noviembre de 2019, vienen en dos archivos, que la función une. Requiere conexión a internet y el paquete \code{sf}, que no se instala junto con \code{importinegi}: se instala con \code{install.packages("sf")}.
#'
#' La capa pesa el doble que la tabla. En la edición de noviembre de 2026, todo el país pesa 1.1 GB y ocupa cerca de 5.5 GB de memoria; R llega a usar unos 9 GB al leerlo. Si no hace falta la geometría, conviene usar \code{\link{denue_tablas}}, que también trae la latitud y la longitud.
#'
#' @section Entidades federativas:
#' Por omisión, la función descarga Aguascalientes, también cuando se indica \code{actividad}, y avisa cuánto pesa todo el país. Con \code{"nacional"} combina las 32 entidades en una sola capa. En 2011, el archivo de Zacatecas que publica el INEGI es el de 2010: la función devuelve esos datos y lo avisa.
#'
#' @section Contenido de las tablas:
#' Las columnas tienen los nombres, los tipos y las marcas de \code{\link{denue_tablas}}. La columna con la geometría se llama \code{GEOMETRY}. En 2010, en 2011 y en siete archivos de noviembre de 2019, la capa trae además \code{OID}, un número consecutivo que no identifica al establecimiento.
#'
#' Los archivos SHP cortan los textos largos: por ejemplo, el tipo de centro comercial (\code{TIPOCENCOM}), a 30 letras, y en 2012, el nombre de la actividad (\code{NOMBRE_ACT}), del que casi siempre queda solo el sector. De octubre de 2016 a noviembre de 2018, \code{TIPOCENCOM} está vacío si el establecimiento se ubica en un hospital, un centro médico o una clínica. El texto completo está en \code{\link{denue_tablas}}. La función completa el estrato de personal ocupado, que en 2015 viene cortado.
#'
#' En algunos archivos, el INEGI perdió letras con acento, que la función repone. Trece SHP perdieron todas las Á y las Í mayúsculas: el de Coahuila en marzo de 2017 y, en marzo de 2018, los de ocho entidades y cuatro grupos de actividades. En noviembre de 2023 y en las dos ediciones de 2024 faltan en cerca de 1 de cada 100 establecimientos. La letra se deduce de las que la rodean o de la misma palabra, completa en otro renglón. En esos trece archivos, 99.99 % de las letras repuestas coincide con la tabla; la función puede fallar en palabras poco comunes y en nombres que existen con las dos letras, como Morán y Morín.
#'
#' La función no usa siete archivos SHP de las ediciones de 2012 a 2021 y arma sus puntos con la latitud y la longitud de la tabla, con un aviso. Seis están incompletos: el de Chiapas en 2012 y los de cinco actividades entre 2016 y 2021. El de Aguascalientes en noviembre de 2019 tiene la geometría dañada. En varias ediciones, unos cuantos puntos están fuera del país o de su entidad, por errores del directorio; la función los conserva.
#'
#' @section Proyección cartográfica:
#' Desde 2012, la capa no tiene proyección cartográfica: sus coordenadas son geográficas (longitud y latitud, en grados), con datum WGS 84. El INEGI las declara de varias maneras; la función las devuelve todas como EPSG:4326, sin cambiarlas. En 2010 y 2011, la capa usa la proyección Cónica Conforme de Lambert, con datum ITRF92 (equivale a EPSG:6362). Al terminar, la función la describe en un mensaje.
#'
#' Para sobreponer los puntos a las capas de \code{\link{sig_mg}}, que usan la proyección Cónica Conforme de Lambert, se transforman con \code{sf::st_transform()}, como en los ejemplos.
#'
#' @inheritParams denue_tablas
#' @param year Año de la edición en formato numérico. Es obligatorio. Los años disponibles, desde 2010, se consultan con \code{bases_importinegi("denue_mapas")}: la lista se actualiza sin instalar otra versión del paquete.
#'
#' @examples
#'
#' # Consulta las ediciones disponibles, sin descargar nada
#' ediciones = bases_importinegi("denue_mapas")
#'
#' \dontrun{
#' # Descarga los establecimientos de Aguascalientes, la entidad por omisión
#' aguascalientes = denue_mapas(year = 2026, mes = "noviembre")
#'
#' # Descarga las farmacias de Colima, con y sin minisúper
#' farmacias = denue_mapas(2026, "noviembre", estado = "Colima",
#'                        actividad = c("464111", "464112"))
#'
#' # Sobrepone las farmacias a los municipios del Marco Geoestadístico
#' municipios = sig_mg(2025, "municipios", estado = "Colima")
#' farmacias.ccl = sf::st_transform(farmacias, sf::st_crs(municipios))
#' plot(sf::st_geometry(municipios))
#' plot(sf::st_geometry(farmacias.ccl), add = TRUE, pch = 20)
#'
#' # Consulta la dirección del archivo descargado
#' attr(farmacias, "fuente")
#' }
#' @return Un objeto de clase \code{sf}: un data.frame con una fila por establecimiento, las columnas del directorio y la columna \code{GEOMETRY}, con los puntos. El atributo \code{"fuente"} contiene la dirección de los archivos descargados.
#' @seealso \code{\link{bases_importinegi}} para consultar, sin descargar nada, las ediciones disponibles y cuánto pesan. \code{\link{denue_tablas}} para descargar los mismos establecimientos sin geometría. \code{\link{sig_mg}} para las capas del Marco Geoestadístico. \code{\link{importinegi}} para las opciones de descarga. La viñeta \code{vignette("denue")} explica las dos funciones con ejemplos.
#' @export
denue_mapas <- function(year, mes = NULL, estado = NULL, actividad = NULL, scian = NULL) {
  if (missing(year)) {
    year <- NULL
  }
  denue_obtener(year, mes, estado, actividad, scian, formato = "shp")
}

# Lectura de la capa -------------------------------------------------------------------
#
# Lo que solo usa denue_mapas(); lo comun con denue_tablas() esta en R/denue.R. Los
# SHP son de puntos, con las mismas columnas que el CSV. De los 1 356 revisados:
#
#   - Siete no se usan (denue_danados()): los puntos se arman con la latitud y la
#     longitud de su CSV, que esta completo.
#   - En trece, de marzo de 2017 y de 2018, el INEGI codifico dos veces el texto y se
#     perdieron todas las "A" y las "I" mayusculas con acento. El metodo comun las
#     repone (texto_deshacer_perdidas()).
#   - De 10/2016 a 11/2018, el tipo de centro comercial "HOSPITAL, CENTRO MEDICO O
#     CLINICA" no cupo en su campo y viene vacio. No se repone, porque otros
#     establecimientos tampoco traen su tipo.
#   - 1 291 no declaran la codificacion del texto, que cambia entre ediciones
#     (UTF-8 en 2011, 2015 y de 10/2016 a 11/2018; Latin-1 en casi todas las
#     demas), y cuatro declaran una que no es: decide el contenido, como en todo el
#     paquete (texto_ordenar()).
#   - En seis de 2010, el nombre de la capa tiene acentos, y en dos de 2012, los
#     nombres de los campos (denue_abrir_shp() y denue_nombres_campos()).
#   - Las coordenadas son geograficas con datum WGS 84 desde 2012, escritas de
#     cinco maneras que sf no toma por iguales, y Conica Conforme de Lambert en
#     2010 y 2011 (denue_coordenadas()).

# SHP que no se usan, revisados el 25 de diciembre de 2026.
denue_danados <- function() {
  incompleto <- "est\u00e1 incompleto"
  data.frame(
    edicion = c("2012", "2016/01", "2016/01", "2018/11", "2019/11", "2019/11", "2021/11"),
    corte = c("entidad", "actividad", "actividad", "actividad", "entidad", "actividad", "actividad"),
    clave = c("07", "61", "93", "46321-46531", "01", "62", "31-33"),
    motivo = c(rep(incompleto, 4), "tiene la geometr\u00eda da\u00f1ada", rep(incompleto, 2)),
    stringsAsFactors = FALSE
  )
}

denue_llave <- function(archivos) {
  paste(archivos$edicion, archivos$corte, archivos$clave)
}

# Los SHP de una edicion, con el CSV en el lugar de los que no se pueden usar.
denue_sustituir_danados <- function(propios) {
  capas <- propios[propios$formato == "shp", , drop = FALSE]
  tablas <- propios[propios$formato == "csv", , drop = FALSE]
  malas <- which(denue_llave(capas) %in% denue_llave(denue_danados()))
  gemelas <- match(paste(denue_llave(capas[malas, ]), capas$parte[malas]), paste(denue_llave(tablas), tablas$parte))
  capas[malas[!is.na(gemelas)], ] <- tablas[gemelas[!is.na(gemelas)], ]
  capas
}

# Descarga un SHP y lo lee: devuelve las columnas (`datos`) y los puntos
# (`geometria`) de lo que se pidio, y su direccion (`url`). Si no se puede usar,
# lo mismo a partir del CSV, que se busca en `tablas`.
denue_leer_capa <- function(archivo, destino, claves, actividad, tablas) {
  if (archivo$formato == "csv") {
    danados <- denue_danados()
    motivo <- danados$motivo[match(denue_llave(archivo), denue_llave(danados))]
    return(denue_capa_de_tabla(archivo, destino, claves, actividad, motivo))
  }
  descarga <- denue_descargar(archivo, destino)
  leido <- FALSE
  on.exit(if (!leido || !descarga$conservar) unlink(descarga$zip), add = TRUE)
  capa <- tryCatch(denue_abrir_shp(descarga$zip), error = function(e) e)
  motivo <- if (inherits(capa, "error")) {
    "no se pudo leer"
  } else if (denue_colapsada(sf::st_geometry(capa))) {
    "tiene la geometr\u00eda da\u00f1ada"
  }
  if (!is.null(motivo)) {
    gemela <- match(paste(archivo$clave, archivo$corte, archivo$parte), paste(tablas$clave, tablas$corte, tablas$parte))
    if (is.na(gemela)) {
      detener(
        "El SHP ", denue_describir(archivo), " ", motivo,
        if (inherits(capa, "error")) paste0(" (", sub("[.]$", "", conditionMessage(capa)), ")"),
        ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
      )
    }
    return(denue_capa_de_tabla(tablas[gemela, ], NULL, claves, actividad, motivo))
  }

  geometria <- denue_coordenadas(sf::st_geometry(capa), archivo$edicion)
  datos <- sf::st_drop_geometry(capa)
  # No se conservan dos copias de las columnas mientras se limpian
  capa <- NULL
  names(datos) <- denue_nombres_campos(names(datos), archivo$edicion)
  datos <- denue_ordenar_columnas(datos)
  filas <- denue_filas(datos, archivo$corte, claves, actividad)
  datos <- datos[filas, , drop = FALSE]
  geometria <- geometria[filas]
  datos <- denue_corregir_coordenadas(datos, geometria, archivo)
  leido <- TRUE
  list(datos = denue_limpiar(datos), geometria = geometria, url = descarga$url)
}

# La capa de un archivo armada con su CSV, con un mensaje que lo dice (regla A-9).
denue_capa_de_tabla <- function(archivo, destino, claves, actividad, motivo) {
  message(
    "El SHP ", denue_describir(archivo), " ", motivo, ": los puntos se arman con la latitud y la longitud de la tabla."
  )
  leida <- denue_leer_tabla(archivo, destino, claves, actividad)
  leida$geometria <- denue_puntos(leida$datos)
  leida
}

# "de Aguascalientes de noviembre de 2019" o "de la actividad 61 de enero de 2016".
denue_describir <- function(archivo) {
  estados <- inegi_estados()
  que <- if (archivo$corte == "entidad") {
    paste("de", estados$nombre[match(archivo$clave, estados$clave)])
  } else {
    paste("de la actividad", archivo$clave)
  }
  ediciones <- registro_tabla("denue_ediciones")
  paste(que, "de", denue_nombre(ediciones[match(archivo$edicion, ediciones$clave), ]))
}

# Puntos con la longitud y la latitud de una tabla.
denue_puntos <- function(datos) {
  if (nrow(datos) == 0) {
    return(sf::st_sfc(crs = 4326))
  }
  sf::st_geometry(
    sf::st_as_sf(datos[c("LONGITUD", "LATITUD")], coords = c("LONGITUD", "LATITUD"), crs = 4326, na.fail = FALSE)
  )
}

# Lee la capa de un zip sin descomprimirla en el disco: la mas grande ocuparia 3.7
# GB. Si sf no la puede leer asi, se extrae con otro nombre: en seis archivos de
# 2010, el de la capa tiene acentos en una pagina de codigos de DOS ("DENUE
# M\x82xico.shp").
denue_abrir_shp <- function(zip) {
  indice <- zip_indice_local(zip)
  shp <- denue_ubicar_shp(indice, zip)
  if (!is.na(shp$original)) {
    dentro <- paste0("/vsizip/", normalizePath(zip, winslash = "/"), "/", shp$original)
    capa <- tryCatch(denue_leer_shp(dentro), error = function(e) NULL)
    if (!is.null(capa)) {
      return(capa)
    }
  }
  nombres <- tolower(indice$nombre)
  partes <- indice[
    tools::file_path_sans_ext(nombres) == tools::file_path_sans_ext(tolower(shp$nombre)) &
      grepl("[.](shp|shx|dbf|prj|cpg)$", nombres), , drop = FALSE
  ]
  zip_exigir_metodos(partes, nombre_inegi(zip), zip_consejo_capa())
  carpeta <- tempfile("importinegi_")
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  for (i in seq_len(nrow(partes))) {
    extension <- tolower(tools::file_ext(partes$nombre[i]))
    zip_local_entrada(zip, partes[i, ], file.path(carpeta, paste0("capa.", extension)))
  }
  denue_leer_shp(file.path(carpeta, "capa.shp"))
}

# Lee un SHP como marcogeo_leer(), sin convertir su texto (ENCODING vacio), y lo deja
# en UTF-8 (texto_ordenar()). No es la misma funcion porque esta capa se lee dentro
# del zip, donde sf no tiene a la mano lo que declara el archivo; solo serviria para
# desempatar. Si los nombres de los campos tienen acentos, sf no la puede leer asi:
# se pide como Latin-1, y texto_ordenar() pone los signos que esa pagina no tiene.
denue_leer_shp <- function(ruta) {
  leer <- function(codificacion) {
    suppressWarnings(capa_sin_borrados(
      sf::st_read(ruta, quiet = TRUE, stringsAsFactors = FALSE, options = paste0("ENCODING=", codificacion)),
      sub("shp$", "dbf", ruta)
    ))
  }
  datos <- tryCatch(leer(""), error = function(e) leer("ISO-8859-1"))
  texto_completar_signos(nulos_a_na(texto_ordenar(datos)))
}

# Fila del indice de un zip con su capa. En noviembre de 2017, los de Michoacan y de
# la construccion traen dos versiones: se lee la que tiene el nombre de las demas
# ("denue_inegi_16_.shp").
denue_ubicar_shp <- function(indice, zip) {
  capas <- indice[grepl("[.]shp$", tolower(indice$nombre)), , drop = FALSE]
  if (nrow(capas) == 0) {
    detener("El archivo ", nombre_inegi(zip), " no contiene ninguna capa.")
  }
  habituales <- grepl("^denue_inegi_[0-9_-]*[.]shp$", tolower(basename(capas$nombre)))
  if (any(habituales)) {
    capas <- capas[habituales, , drop = FALSE]
  }
  capas[which.max(capas$tamano), , drop = FALSE]
}

# Nombres vigentes de los campos de un SHP. En 2012, los de Coahuila y la Ciudad de
# Mexico se llaman como los titulos del CSV, cortados a diez bytes ("Nombre d_1").
# Estan en el mismo orden que los de las demas entidades, y de ahi se toman.
denue_nombres_campos <- function(nombres, edicion) {
  de_2012 <- c(
    "D_LLAVE", "NIC", "NOP", "CVE_ENT", "ENTIDAD", "CVE_MUN", "MUNICIPIO", "CVE_LOC", "LOCALIDAD", "AGEB", "MANZANA",
    "NOM_ESTAB", "NOM_PROPIE", "TIPO_CALLE", "CALLE", "TIPO_VIAL1", "CALLE_1", "TIPO_VIAL2", "CALLE_2", "TIPO_VIAL3",
    "CALLE_3", "NUMERO_EXT", "EDIFICIO", "NUMERO_INT", "TIPO_ASENT", "COLONIA", "COD_POSTAL", "TELEFONO1", "TELEFONO2",
    "EXT_TEL1", "EXT_TEL2", "FAX", "CLASE_ACT", "DESC_ACT", "CENTRO_COM", "NUM_LOCAL", "CORREOELEC", "WWW",
    "CORREOELE2", "TIPO_ESTAB", "TIPO_UE", "EST_PEROCU", "DES_PEROCU", "ESTATUS", "ALTA", "LATITUD", "LONGITUD"
  )
  if (edicion == "2012" && length(nombres) == length(de_2012) && !"CVE_ENT" %in% toupper(nombres)) {
    nombres <- de_2012
  }
  denue_renombrar(nombres, edicion)
}

# Dice si todos los puntos de un archivo estan en un mismo lugar, como en el SHP de
# Aguascalientes de noviembre de 2019 (en el Pacifico, a 10.258 N y 124.446 O).
denue_colapsada <- function(geometria) {
  if (length(geometria) < 2) {
    return(FALSE)
  }
  caja <- unname(as.numeric(sf::st_bbox(geometria)))
  anyNA(caja) || (caja[3] - caja[1] < 1e-6 && caja[4] - caja[2] < 1e-6)
}

# Declara igual las coordenadas de todos los archivos: EPSG:4326 en los que traen
# coordenadas geograficas con datum WGS 84, o no declaran nada desde 2012. No las
# cambia. Las proyectadas (2010 y 2011) quedan como las declara el INEGI.
denue_coordenadas <- function(geometria, edicion) {
  crs <- sf::st_crs(geometria)
  descripcion <- if (!is.na(crs)) crs_describir(crs)
  geografica <- if (is.null(descripcion)) {
    as.integer(substr(edicion, 1, 4)) >= 2012L
  } else {
    descripcion$geografica && identical(descripcion$epsg, 4326L)
  }
  if (!geografica) {
    return(geometria)
  }
  suppressWarnings(sf::st_set_crs(geometria, 4326))
}

# En noviembre de 2019, los SHP de Guanajuato y Quintana Roo y los de las
# actividades 48-49 y 52 traen bien la geometria, pero su latitud y su longitud
# valen 9.99999 y -.99999: se toman de la geometria, con un mensaje (regla A-9).
denue_corregir_coordenadas <- function(datos, geometria, archivo) {
  if (nrow(datos) == 0 || !isTRUE(sf::st_is_longlat(geometria))) {
    return(datos)
  }
  latitud <- suppressWarnings(as.numeric(datos$LATITUD))
  longitud <- suppressWarnings(as.numeric(datos$LONGITUD))
  en_mexico <- latitud > 14 & latitud < 33.5 & longitud > -119 & longitud < -86
  if (mean(en_mexico %in% TRUE) > 0.5) {
    return(datos)
  }
  message(
    "El SHP ", denue_describir(archivo), " trae da\u00f1adas las columnas `LATITUD` y `LONGITUD`: se toman de la geometr\u00eda."
  )
  puntos <- sf::st_coordinates(geometria)
  datos$LATITUD <- unname(puntos[, 2])
  datos$LONGITUD <- unname(puntos[, 1])
  datos
}

# Une los puntos de varios archivos y les agrega las columnas ya unidas.
denue_armar_capa <- function(datos, geometrias) {
  llenas <- lengths(geometrias) > 0
  geometrias <- if (any(llenas)) geometrias[llenas] else geometrias[1]
  referencia <- sf::st_crs(geometrias[[1]])
  geometrias <- lapply(geometrias, function(geometria) {
    # En 2011, el archivo de Zacatecas es el de 2010 y escribe de otra manera la
    # misma proyeccion
    if (!isTRUE(sf::st_crs(geometria) == referencia) &&
        marcogeo_misma_proyeccion(sf::st_crs(geometria), referencia)) {
      geometria <- suppressWarnings(sf::st_set_crs(geometria, referencia))
    }
    geometria
  })
  geometria <- if (length(geometrias) == 1) geometrias[[1]] else do.call(c, geometrias)
  nombrar_geometria(sf::st_set_geometry(datos, geometria))
}
