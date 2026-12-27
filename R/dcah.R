# Delimitacion de Colonias y otros Asentamientos Humanos (DCAH): ediciones,
# descarga y lectura -------------------------------------------------------------
#
# El INEGI publica cada año los poligonos de las colonias y otros asentamientos
# humanos que le entregan o validan los municipios. Cada edicion es una sola capa
# en shapefile, y trae tambien los poligonos de los años anteriores.
#
# La capa se publica en 33 zip por edicion, uno de todo el pais y uno por entidad,
# con el mismo contenido. Las ediciones estan en la tabla `dcah_productos` del
# registro, y la direccion y el tamaño de cada zip, en `dcah_archivos`; las dos se
# generan con data-raw/dcah.R.
#
# Casi todo el peso de cada zip es un catalogo nacional en PDF, que se repite en
# el de cada entidad. Se descargan solo los archivos de la capa, con solicitudes
# parciales (ver "Fuentes" en utils-zip-remoto.R).
#
# La funcion devuelve la capa como la publica el INEGI: no cambia la geometria,
# las coordenadas ni las claves, y conserva el codigo postal "00000", que el
# INEGI escribe donde no tiene el dato (decision del autor, 25-dic-2026). Pasa a
# mayusculas los nombres de las columnas, que desde 2025 vienen en minusculas.

# Ediciones y archivos ------------------------------------------------------------

# Una fila por edicion, de la mas antigua a la mas reciente. `year` es el año del
# titulo: el INEGI publico la edicion 2023 en 2024, y su catalogo le da ese año.
dcah_ediciones <- function() {
  ediciones <- registro_tabla("dcah_productos")
  ediciones <- ediciones[registro_se_lee("sig_dcah", ediciones$year), , drop = FALSE]
  ediciones <- ediciones[order(ediciones$year), ]
  rownames(ediciones) <- NULL
  ediciones
}

# Archivos de una edicion, uno por clave de entidad ("00" es todo el pais).
dcah_archivos <- function(year, claves) {
  archivos <- registro_tabla("dcah_archivos")
  archivos <- archivos[archivos$year == year, ]
  filas <- match(claves, archivos$entidad)
  if (anyNA(filas)) {
    detener(
      "El registro de bases de datos no tiene el archivo de ", marcogeo_lista_entidades(claves[is.na(filas)]),
      " de la edici\u00f3n ", year, " de la Delimitaci\u00f3n de Colonias y otros Asentamientos Humanos."
    )
  }
  archivos <- archivos[filas, ]
  rownames(archivos) <- NULL
  archivos
}

# Claves de las entidades pedidas: "00" para todo el pais o una o varias claves.
# Sin `estado`, todo el pais: la capa pesa unos 40 MB.
dcah_claves <- function(estado = NULL) {
  if (is.null(estado)) {
    return("00")
  }
  claves <- estados_claves(estado)
  if ("00" %in% claves) "00" else sort(claves)
}

# Entidades de unos archivos, para los mensajes: "todo el pais", "Colima, Nayarit"
# o, si son muchas, "32 entidades".
dcah_lugares <- function(claves) {
  if (identical(claves, "00")) {
    "todo el pa\u00eds"
  } else if (length(claves) > 6) {
    paste(length(claves), "entidades")
  } else {
    marcogeo_lista_entidades(claves)
  }
}

# Descarga --------------------------------------------------------------------------

# Carpeta donde se guardan las descargas: la copia local del usuario si la
# activo (opcion importinegi.cache) o, si no, una carpeta temporal que dura la
# sesion de R. Asi, pedir otra vez una entidad no repite la descarga, y si una
# llamada de varias se interrumpe, las que ya se descargaron se conservan (D-5).
dcah_ruta_local <- function(nombre) {
  carpeta <- if (isTRUE(getOption("importinegi.cache", FALSE))) {
    file.path(inegi_cache_dir(), "dcah")
  } else {
    file.path(tempdir(), "importinegi", "dcah")
  }
  file.path(carpeta, nombre)
}

# Zip locales de la capa. Los archivos por entidad se llaman igual en todas las
# ediciones ("06_colima.zip"): el nombre local lleva el año.
dcah_destino <- function(archivos) {
  dcah_ruta_local(paste0("dcah_", archivos$year, "_", archivos$entidad, ".zip"))
}

# Dice que se toma de la copia local y que se descarga, con su tamaño.
dcah_avisar_descarga <- function(archivos) {
  guardados <- vapply(dcah_destino(archivos), function(ruta) file.exists(ruta) && zip_completo(ruta), logical(1))
  edicion <- paste0("la Delimitaci\u00f3n de Colonias y otros Asentamientos Humanos de ", archivos$year[1], ": ")
  if (any(guardados)) {
    message("Usando la copia local de ", edicion, dcah_lugares(archivos$entidad[guardados]), ".")
  }
  if (!all(guardados)) {
    message(
      "Descargando ", edicion, dcah_lugares(archivos$entidad[!guardados]), " (",
      tamano_texto(archivos$bytes_capa[!guardados]), ") ..."
    )
  }
  invisible(NULL)
}

# Zip local con los archivos de la capa ("asentamientos.shp", "asentamientos.dbf"
# ...). Si no se tiene, se arma con esos archivos, que se descargan del zip del
# INEGI sin descargar el resto. Si el servidor no atiende las solicitudes
# parciales, el zip se descarga completo, con un aviso, y se conserva (D-7).
dcah_paquete <- function(archivo) {
  destino <- dcah_destino(archivo)
  if (file.exists(destino) && zip_completo(destino)) {
    return(destino)
  }
  url <- inegi_url(archivo$ruta)
  completo <- dcah_ruta_local(paste0(archivo$year, "_", basename(url)))
  fuente <- if (file.exists(completo) && zip_completo(completo)) {
    zip_fuente_local(completo)
  } else {
    zip_fuente_remota(url, completo, tamano_texto(archivo$bytes))
  }
  capa <- paste0(archivo$entidad, "as")
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), capa)
  completa <- !is.null(partes) && !anyDuplicated(partes$extension) &&
    all(c("shp", "shx", "dbf") %in% partes$extension)
  if (!completa) {
    detener(
      "El archivo ", basename(url), " no tiene la estructura esperada: no contiene completa la capa ", comillas(capa),
      ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  zip_fuente_empacar(fuente, partes, paste0("asentamientos.", partes$extension), destino, progreso = TRUE)
  destino
}

# Lectura -----------------------------------------------------------------------------

# Lee la capa de una entidad o la de todo el pais. El INEGI no declara de la misma
# manera la codificacion del texto en todas las ediciones: lo resuelve
# marcogeo_leer().
dcah_leer <- function(archivo) {
  paquete <- dcah_paquete(archivo)
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  extraido <- tryCatch(zip_extraer_completo(paquete, carpeta), error = function(e) e)
  if (inherits(extraido, "error")) {
    # Una copia dañada no debe quedarse: la siguiente llamada la descarga otra vez
    unlink(paquete)
    detener(
      "La capa de ", dcah_lugares(archivo$entidad), " de ", archivo$year, " lleg\u00f3 incompleta o da\u00f1ada (",
      sub("[.]$", "", conditionMessage(extraido)), "). Intenta de nuevo."
    )
  }
  datos <- marcogeo_leer(file.path(carpeta, "asentamientos.shp"), marcas = c("NULL", usyv_marcas()))
  nombres_en_mayusculas(datos)
}

# Mensajes al terminar -------------------------------------------------------------------
#
# Los dos que siguen devuelven NULL si la capa no trae las columnas que necesitan:
# si una edicion las cambia, la capa se puede descargar de todas maneras.

# Cuantos asentamientos y municipios trae la capa. La delimitacion no cubre todos
# los municipios, y nada en la tabla lo dice (decision del autor, 25-dic-2026).
dcah_mensaje_cobertura <- function(datos) {
  if (!all(c("CVE_ENT", "CVE_MUN") %in% names(datos))) {
    return(NULL)
  }
  numero <- function(valor) format(valor, big.mark = ",")
  municipios <- length(unique(paste0(datos$CVE_ENT, datos$CVE_MUN)))
  paste0(
    "La capa tiene ", numero(nrow(datos)), if (nrow(datos) == 1) " asentamiento" else " asentamientos", " de ",
    numero(municipios), if (municipios == 1) " municipio" else " municipios",
    ". La delimitaci\u00f3n no cubre todos los municipios del pa\u00eds: ver ?sig_dcah."
  )
}

# Aviso de los asentamientos en los que CVEGEO no es la union de las otras cuatro
# claves; NULL si no hay ninguno. Son nueve en la edicion 2026 y ninguno en las
# anteriores. Se devuelven como los publica el INEGI (decision del autor,
# 25-dic-2026): en cuatro no se puede saber cual de las dos claves es la correcta.
# Se buscan en los datos, y no en una lista, para que el aviso sirva tambien en las
# ediciones que siguen.
dcah_mensaje_claves <- function(datos) {
  partes <- c("CVE_ENT", "CVE_MUN", "CVE_LOC", "CVE_ASEN")
  if (!all(c("CVEGEO", partes) %in% names(datos))) {
    return(NULL)
  }
  unidas <- do.call(paste0, unname(as.list(sf::st_drop_geometry(datos)[partes])))
  n <- sum(datos$CVEGEO != unidas, na.rm = TRUE)
  if (n == 0) {
    return(NULL)
  }
  paste0(
    "En ", format(n, big.mark = ","), if (n == 1) " asentamiento" else " asentamientos",
    ", el INEGI public\u00f3 una clave `CVEGEO` que no coincide con CVE_ENT, CVE_MUN, CVE_LOC y CVE_ASEN: se ",
    if (n == 1) "devuelve" else "devuelven",
    " sin corregir. Para identificar cada asentamiento, usa esas cuatro columnas juntas."
  )
}

# Motor de sig_dcah(). Devuelve siempre una sola capa, un objeto de clase sf, con
# los nombres de las columnas en mayusculas y la de geometria llamada GEOMETRY. Al
# terminar dice en mensajes que cubre la capa, si trae claves que no coinciden y
# cual es su proyeccion cartografica.
dcah_obtener <- function(year, estado = NULL) {
  year <- validar_year(year, dcah_ediciones()$year, "sig_dcah")
  archivos <- dcah_archivos(year, dcah_claves(estado))
  requiere_paquete("sf")
  dcah_avisar_descarga(archivos)
  partes <- lapply(seq_len(nrow(archivos)), function(i) dcah_leer(archivos[i, ]))
  datos <- nombrar_geometria(marcogeo_combinar(partes))
  attr(datos, "fuente") <- inegi_url(archivos$ruta)
  for (aviso in c(dcah_mensaje_cobertura(datos), dcah_mensaje_claves(datos))) {
    message(aviso)
  }
  message(crs_mensaje(datos) %||% paste0(
    "El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella. ",
    "La secci\u00f3n \"Proyecci\u00f3n cartogr\u00e1fica\" de ?sig_dcah dice cu\u00e1l es."
  ))
  datos
}

# Consulta ---------------------------------------------------------------------------------

# Ediciones de la Delimitacion de Colonias para bases_importinegi(): una fila por
# edicion. Hay una sola capa, asi que `tablas` queda en NA, y el tamaño es el de
# esa capa para todo el pais, que es lo que se descarga.
dcah_bases <- function() {
  ediciones <- dcah_ediciones()
  filas <- lapply(seq_len(nrow(ediciones)), function(i) {
    edicion <- ediciones[i, ]
    data.frame(
      proyecto = "sig_dcah",
      year = edicion$year,
      modulo = NA_character_,
      base = "dcah",
      descripcion = edicion$titulo,
      tablas = NA_character_,
      cobertura = "nacional y por entidad",
      formato = edicion$formato,
      tamano_mb = round(dcah_archivos(edicion$year, "00")$bytes_capa / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
