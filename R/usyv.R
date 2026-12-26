# Uso del Suelo y Vegetacion (USYV): series, capas, descarga y lectura ----------
#
# El INEGI publica la Informacion de la Carta de Uso del Suelo y Vegetacion a
# escala 1:250 000 por series, cada una con un año base. Cada serie es un
# archivo zip con capas de todo el pais en shapefile. Las series estan en la
# tabla `usyv_productos` del registro y sus capas, con el nombre de su archivo y
# su tamaño, en `usyv_capas`; las dos se generan con data-raw/usyv.R.
#
#   Series I a VI. Una capa por tema: solo la vegetacion en la I, cinco capas
#       en la II y de 13 a 14 de la III a la VI.
#   Series VII y VIII. Una sola capa, que reune los temas (la "capa union"). La
#       serie VI la tiene ademas de las otras 13.
#
# El producto pesa de 206 MB a 1.2 GB. Cada archivo de cada capa esta comprimido
# por separado, asi que se descargan solo los de la capa pedida, con
# solicitudes parciales (ver "Fuentes" en utils-zip-remoto.R). La carpeta y el
# nombre de los archivos cambian con la serie: por eso el registro guarda el
# nombre de cada capa, y se busca en el zip sin distinguir mayusculas.
#
# De la serie VI hay dos capas union: la que el INEGI publico sola en 2016
# (producto 889463173359) y la del Conjunto Nacional de 2017, que es la que
# descarga la funcion (decision del autor, 24-dic-2026).
#
# La funcion devuelve cada capa como la publica el INEGI: no cambia la geometria
# ni las coordenadas, ni equipara las clases de una serie con las de otra. Pasa
# a mayusculas los nombres de las columnas, que cambian de forma entre series,
# convierte en NA el texto "NULL" y las marcas de usyv_marcas(), y deja vacios
# los puntos sin coordenadas validas (ver usyv_vaciar_puntos()).

# Series y capas ---------------------------------------------------------------------

# Vocabulario de `capa`, en el orden en que se presentan. Son nombres del
# paquete, iguales en todas las series. `letra` es la que identifica a la capa en
# el nombre de su archivo; la "a" cambia de significado: en la serie II son los
# puntos de actividades y, desde la III, los poligonos de aspecto de matorral.
usyv_vocabulario <- function() {
  data.frame(
    capa = c(
      "union", "vegetacion", "agricultura", "aspecto_matorral", "nomadismo", "altura_vegetacion", "cobertura_arborea",
      "erosion", "especies", "cultivos", "actividades", "actividades_pecuarias", "actividades_forestales",
      "otras_actividades", "sitios_importancia_ecologica", "lineas_importancia_ecologica"
    ),
    letra = c(NA, "v", "g", "a", "n", "h", "d", "r", "e", "c", "a", "p", "f", "o", "i", "l"),
    stringsAsFactors = FALSE
  )
}

# Series de la carta y su año base, del registro (usyv_productos.csv, en
# data-raw). El año base sale de las guias de interpretacion del INEGI. La serie
# I se elaboro en la decada de 1980: el INEGI usa 1985 en sus estadisticas. El
# servicio de productos no da el año base de todas las series; para agregar una,
# se anotan en el CSV su numero y su año base, y data-raw/usyv.R completa lo
# demas.
usyv_series <- function() {
  usyv_ediciones()[c("serie", "year")]
}

# Valores que el INEGI usa en lugar de un dato y que se devuelven como NA. En
# esta carta, "No aplicable" es la marca mas frecuente. "No disponible" y
# "Ninguno" se conservan como texto.
usyv_marcas <- function() {
  c(marcas_no_aplica(), "NO APLICABLE")
}

# Una fila por serie, de la mas antigua a la mas reciente.
usyv_ediciones <- function() {
  ediciones <- registro_tabla("usyv_productos")
  ediciones <- ediciones[registro_se_lee("sig_usyv", ediciones$year), , drop = FALSE]
  ediciones <- ediciones[order(ediciones$year), ]
  rownames(ediciones) <- NULL
  ediciones
}

# Capas de todas las series, del registro. Las que no estan en el vocabulario de
# esta version se omiten: solo las conoce una version posterior.
usyv_capas_registro <- function() {
  capas <- registro_tabla("usyv_capas")
  capas[capas$capa %in% usyv_vocabulario()$capa, , drop = FALSE]
}

# Capas de una serie, en el orden del vocabulario.
usyv_capas_edicion <- function(year) {
  capas <- usyv_capas_registro()
  capas <- capas[capas$year == year, ]
  capas <- capas[order(match(capas$capa, usyv_vocabulario()$capa)), ]
  rownames(capas) <- NULL
  capas
}

# Lista de las capas de una serie para los mensajes, con el tamaño de la
# descarga de cada una cuando se conoce.
usyv_lista_capas <- function(year) {
  capas <- usyv_capas_edicion(year)
  tamanos <- vapply(capas$bytes, function(bytes) {
    if (is.na(bytes)) "" else paste0(" (", tamano_texto(bytes), ")")
  }, character(1))
  paste0("\"", capas$capa, "\"", tamanos, collapse = ", ")
}

# Series que tienen una capa, como texto: "la serie III", "las series VI a VIII"
# o, si no son seguidas, "las series I, III y V".
usyv_series_con <- function(capa) {
  ediciones <- usyv_ediciones()
  capas <- usyv_capas_registro()
  cuales <- which(ediciones$year %in% capas$year[capas$capa == capa])
  series <- ediciones$serie[cuales]
  n <- length(series)
  if (n == 1) {
    return(paste("la serie", series))
  }
  texto <- if (n > 2 && all(diff(cuales) == 1)) {
    paste(series[1], "a", series[n])
  } else {
    paste(paste(series[-n], collapse = ", "), "y", series[n])
  }
  paste("las series", texto)
}

# Validacion ---------------------------------------------------------------------------

# Nota del error de `year` cuando el año es el de una edicion y no el año base:
# dice con que año se pide esa serie. El catalogo del INEGI da como edicion de la
# serie VII su año base, pero la publico en 2021.
usyv_nota_year <- function(numero) {
  if (numero == 2016) {
    return(paste0(
      "En 2016, el INEGI public\u00f3 aparte la capa uni\u00f3n de la serie VI, que esta funci\u00f3n no descarga; ",
      "la del Conjunto Nacional de 2017 se pide con `year = 2014` y `capa = \"union\"`. "
    ))
  }
  ediciones <- usyv_ediciones()
  serie <- if (numero == 2021) "VII" else ediciones$serie[ediciones$edicion == numero]
  if (length(serie) != 1) {
    return("")
  }
  paste0(
    "En ", numero, ", el INEGI public\u00f3 la serie ", serie, ", que se pide con su a\u00f1o base: `year = ",
    ediciones$year[ediciones$serie == serie], "`. "
  )
}

# Año base de la serie que nombra `year` cuando no es un año sino el numero de
# una serie (7, "VII", "serie VII"), o NA.
usyv_year_de_serie <- function(year) {
  if (is.null(year) || length(year) != 1 || is.na(year) || !(is.numeric(year) || is.character(year))) {
    return(NA_integer_)
  }
  texto <- toupper(sub("^serie +", "", normalizar_texto(year)))
  if (grepl("^[0-9]{1,2}$", texto) && as.integer(texto) > 0) {
    texto <- as.character(utils::as.roman(as.integer(texto)))
  }
  ediciones <- usyv_ediciones()
  ediciones$year[match(texto, ediciones$serie)]
}

# Fila de la serie que corresponde a `year`.
usyv_edicion <- function(year) {
  ediciones <- usyv_ediciones()
  cierre <- paste0(
    " Son los a\u00f1os base de las series ", ediciones$serie[1], " a ", ediciones$serie[nrow(ediciones)], "."
  )
  de_serie <- usyv_year_de_serie(year)
  if (!is.na(de_serie)) {
    detener(
      "`year = ", comillas(year), "` no es un a\u00f1o. La serie ", ediciones$serie[ediciones$year == de_serie],
      " se pide con su a\u00f1o base: `year = ", de_serie, "`. A\u00f1os disponibles en sig_usyv(): ",
      enumerar(ediciones$year), ".", cierre
    )
  }
  numero <- validar_year(year, ediciones$year, "sig_usyv", nota = usyv_nota_year, cierre = cierre)
  ediciones[ediciones$year == numero, ]
}

# Valida `capa` y la devuelve con el nombre del vocabulario.
usyv_capa <- function(capa, edicion) {
  year <- edicion$year
  serie <- paste0("la serie ", edicion$serie, " (", year, ")")
  if (missing(capa) || is.null(capa)) {
    detener("Debes indicar la capa en `capa`. Capas de ", serie, ": ", usyv_lista_capas(year), ".")
  }
  validar_escalar(capa, "capa")
  if (!is.character(capa)) {
    detener("`capa` debe ser el nombre de una capa, entre comillas (por ejemplo, \"vegetacion\").")
  }
  pedida <- capa
  vocabulario <- usyv_vocabulario()$capa
  capa <- vocabulario[match(rnc_normalizar(pedida), rnc_normalizar(vocabulario))]
  if (is.na(capa)) {
    detener(
      "`capa = ", comillas(pedida), "` no es una opci\u00f3n v\u00e1lida. Capas de ", serie, ": ",
      usyv_lista_capas(year), "."
    )
  }
  propias <- usyv_capas_edicion(year)$capa
  if (!capa %in% propias) {
    separadas <- c("actividades_pecuarias", "actividades_forestales")
    pista <- if (capa %in% separadas && "actividades" %in% propias) {
      paste0(
        "En ", serie, ", el INEGI publica juntas las actividades pecuarias y las forestales: usa ",
        "`capa = \"actividades\"`. "
      )
    } else if (capa == "actividades" && all(separadas %in% propias)) {
      paste0(
        "En ", serie, ", el INEGI publica por separado las actividades pecuarias y las forestales: usa ",
        "`capa = \"actividades_pecuarias\"` o `capa = \"actividades_forestales\"`. "
      )
    } else {
      paste0(
        "La serie ", edicion$serie, " (", year, ") no tiene la capa ", comillas(capa), ", que el INEGI publica en ",
        usyv_series_con(capa), ". "
      )
    }
    detener(
      pista, "Capas de esa serie: ", usyv_lista_capas(year),
      ". bases_importinegi(\"sig_usyv\") lista las capas de todas las series."
    )
  }
  capa
}

# Descarga -----------------------------------------------------------------------------

# Carpeta donde se guardan las descargas: la copia local del usuario si la
# activo (opcion importinegi.cache) o, si no, una carpeta temporal que dura la
# sesion de R. Asi, pedir otra vez una capa no repite la descarga.
usyv_ruta_local <- function(nombre) {
  carpeta <- if (isTRUE(getOption("importinegi.cache", FALSE))) {
    file.path(inegi_cache_dir(), "usyv")
  } else {
    file.path(tempdir(), "importinegi", "usyv")
  }
  file.path(carpeta, nombre)
}

# Archivos de una capa en el indice de un zip: las filas de los que lee GDAL,
# con la extension de cada uno, o NULL si no hay ninguno. `archivo` es el nombre
# de la capa en el zip, sin carpeta ni extension; se compara sin distinguir
# mayusculas. Si estuviera en varias carpetas, se toma la menos anidada.
usyv_archivos_capa <- function(indice, archivo) {
  nombres <- tolower(indice$nombre)
  extension <- tools::file_ext(nombres)
  filas <- which(
    tools::file_path_sans_ext(basename(nombres)) == tolower(archivo) &
      extension %in% c("shp", "shx", "dbf", "prj", "cpg")
  )
  if (length(filas) == 0) {
    return(NULL)
  }
  profundidad <- lengths(strsplit(nombres[filas], "/", fixed = TRUE))
  filas <- filas[profundidad == min(profundidad)]
  partes <- indice[filas, ]
  partes$extension <- extension[filas]
  rownames(partes) <- NULL
  partes
}

# Ubica los archivos de una capa en el producto de una serie.
usyv_ubicar <- function(fuente, year, capa) {
  capas <- usyv_capas_edicion(year)
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), capas$archivo[capas$capa == capa])
  completa <- !is.null(partes) && !anyDuplicated(partes$extension) &&
    all(c("shp", "shx", "dbf") %in% partes$extension)
  if (completa) {
    return(partes)
  }
  detener(
    "El archivo ", fuente$nombre, " no tiene la estructura esperada: ",
    if (is.null(partes)) "no contiene la capa " else "no contiene completa la capa ", comillas(capa),
    ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
  )
}

# Zip local con los archivos de una capa, con el nombre de la capa
# ("vegetacion.shp", "vegetacion.dbf"...). Si no se tiene, se arma con los
# archivos de la capa, que se descargan del producto del INEGI sin descargar el
# producto.
#
# Si el servidor no atiende las solicitudes parciales, envia el producto
# completo: se conserva, y las capas se toman de el.
#
# Los tamaños de los avisos salen del indice del producto, que se lee antes de
# descargar la capa.
usyv_paquete <- function(edicion, capa) {
  year <- edicion$year
  destino <- usyv_ruta_local(paste0("usyv_", year, "_", capa, ".zip"))
  if (file.exists(destino) && zip_completo(destino)) {
    message("Usando la copia local de la capa ", comillas(capa), " de ", year, ".")
    return(destino)
  }
  url <- inegi_url(edicion$ruta)
  completo <- usyv_ruta_local(basename(url))
  if (file.exists(completo) && zip_completo(completo)) {
    message("Usando la copia local de ", basename(url), ".")
    fuente <- zip_fuente_local(completo)
  } else {
    fuente <- zip_fuente_remota(url, completo, tamano_texto(edicion$bytes))
    if (isTRUE(fuente$completa) && !isTRUE(fuente$avisado)) {
      message(
        "El servidor del INEGI no permiti\u00f3 descargar solo la capa: se descarg\u00f3 el archivo completo de la ",
        "serie ", edicion$serie, " (", tamano_texto(fuente$tamano), "), que se conserva durante la sesi\u00f3n de R."
      )
    }
  }
  partes <- usyv_ubicar(fuente, year, capa)
  if (identical(fuente$tipo, "remota")) {
    bytes <- sum(partes$comprimido)
    if (bytes > rnc_limite_aviso()) {
      message(
        "La capa ", comillas(capa), " de ", year, " pesa ", tamano_texto(bytes), " y ocupa ",
        tamano_texto(sum(partes$tamano)), " en el disco mientras se lee: la descarga y la lectura pueden tardar ",
        "varios minutos."
      )
    }
    message(
      "Descargando la capa ", comillas(capa), " de Uso del Suelo y Vegetaci\u00f3n, serie ", edicion$serie, " (",
      tamano_texto(bytes), "; es una parte de ", fuente$nombre, ") ..."
    )
  }
  zip_fuente_empacar(fuente, partes, paste0(capa, ".", partes$extension), destino, progreso = TRUE)
  destino
}

# Lectura -------------------------------------------------------------------------------

# Lee una capa. Devuelve una lista con los datos y con `asignada`, TRUE si la
# proyeccion cartografica no la leyo sf sino que se tomo del texto del .prj.
#
# En las series I y II, el .prj es un texto de PROJ y no WKT: sf no lo reconoce y
# la capa queda sin proyeccion. La funcion asigna la que declara ese texto, sin
# transformar las coordenadas (decision del autor, 20-dic-2026).
#
# La codificacion del texto la declara cada archivo (.cpg o pagina de codigos
# del DBF). Los de la serie I no la declaran y los de la IV declaran una pagina
# de codigos de DOS, pero su texto solo tiene caracteres ASCII.
usyv_leer <- function(edicion, capa) {
  paquete <- usyv_paquete(edicion, capa)
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  extraido <- tryCatch(zip_extraer_completo(paquete, carpeta), error = function(e) e)
  if (inherits(extraido, "error")) {
    # Una copia dañada no debe quedarse: la siguiente llamada la descarga otra vez
    unlink(paquete)
    detener(
      "La capa ", comillas(capa), " de ", edicion$year, " lleg\u00f3 incompleta o da\u00f1ada (",
      sub("[.]$", "", conditionMessage(extraido)), "). Intenta de nuevo."
    )
  }
  # En la capa de nomadismo de 2002, el INEGI escribio los numeros con coma decimal
  dbf_coma_decimal(file.path(carpeta, paste0(capa, ".dbf")))
  datos <- marcogeo_leer(file.path(carpeta, paste0(capa, ".shp")), marcas = c("NULL", usyv_marcas()))
  asignada <- FALSE
  if (is.na(sf::st_crs(datos))) {
    declarada <- crs_texto_proj(file.path(carpeta, paste0(capa, ".prj")))
    if (!is.null(declarada)) {
      sf::st_crs(datos) <- declarada
      asignada <- TRUE
    }
  }
  list(datos = datos, asignada = asignada)
}

# Deja con la geometria vacia los puntos sin coordenadas validas, y avisa cuantos
# son. El INEGI publica asi dos puntos de las especies de 2002: en su archivo
# tienen -Inf en lugar de coordenadas. Con ellos, sf no puede dibujar la capa ni
# guardarla en un shapefile. No se toman las coordenadas de la tabla (COORD_X y
# COORD_Y), porque en esa capa no siempre estan en la proyeccion del archivo.
usyv_vaciar_puntos <- function(datos) {
  puntos <- sf::st_geometry(datos)
  if (!inherits(puntos, "sfc_POINT") || all(is.finite(sf::st_bbox(puntos)))) {
    return(datos)
  }
  validos <- vapply(puntos, function(punto) all(is.finite(punto)), logical(1)) | sf::st_is_empty(puntos)
  n <- sum(!validos)
  if (n == 0) {
    return(datos)
  }
  nuevos <- lapply(seq_along(puntos), function(i) if (validos[i]) puntos[[i]] else sf::st_point())
  sf::st_geometry(datos) <- sf::st_sfc(nuevos, crs = sf::st_crs(puntos))
  message(
    n, " de los ", format(nrow(datos), big.mark = ","), " puntos de la capa no ", if (n == 1) "tiene" else "tienen",
    " coordenadas v\u00e1lidas en el archivo del INEGI: se ", if (n == 1) "conserva" else "conservan",
    " con sus datos y con la geometr\u00eda vac\u00eda."
  )
  datos
}

# Texto del mensaje final, que describe la proyeccion cartografica de la capa.
usyv_mensaje <- function(datos, asignada = FALSE) {
  if (asignada) {
    crs <- sf::st_crs(datos)
    descripcion <- crs_describir(crs)
    elipsoide <- crs_parametros(crs)$ellps
    return(paste0(
      "El archivo declara su proyecci\u00f3n cartogr\u00e1fica en un formato que sf no reconoce. Se asign\u00f3 la ",
      "que declara: ", descripcion$tipo, if (!is.null(elipsoide)) paste0(", sobre el elipsoide ", elipsoide),
      if (is.na(descripcion$datum)) {
        "; el archivo no declara el datum."
      } else {
        paste0(", con datum ", descripcion$datum, ".")
      }
    ))
  }
  crs_mensaje(datos) %||% paste0(
    "El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella. ",
    "La secci\u00f3n \"Proyecci\u00f3n cartogr\u00e1fica\" de ?sig_usyv indica la de cada serie."
  )
}

# Motor de sig_usyv(). Devuelve siempre una sola capa, un objeto de clase sf,
# con los nombres de las columnas en mayusculas y la de geometria llamada
# GEOMETRY. Al terminar describe su proyeccion cartografica en un mensaje.
usyv_obtener <- function(year, capa) {
  edicion <- usyv_edicion(year)
  capa <- usyv_capa(capa, edicion)
  requiere_paquete("sf")
  leida <- usyv_leer(edicion, capa)
  datos <- usyv_vaciar_puntos(nombrar_geometria(nombres_en_mayusculas(leida$datos)))
  attr(datos, "fuente") <- inegi_url(edicion$ruta)
  message(usyv_mensaje(datos, leida$asignada))
  datos
}

# Consulta --------------------------------------------------------------------------------

# Series de Uso del Suelo y Vegetacion para bases_importinegi(): una fila por
# serie, con sus capas en `tablas`.
usyv_bases <- function() {
  ediciones <- usyv_ediciones()
  filas <- lapply(seq_len(nrow(ediciones)), function(i) {
    edicion <- ediciones[i, ]
    data.frame(
      proyecto = "sig_usyv",
      year = edicion$year,
      modulo = NA_character_,
      base = paste("serie", edicion$serie),
      descripcion = edicion$titulo,
      tablas = paste(usyv_capas_edicion(edicion$year)$capa, collapse = ", "),
      cobertura = "nacional",
      formato = edicion$formato,
      tamano_mb = round(edicion$bytes / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
