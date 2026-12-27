# Registro de la Delimitacion de Colonias y otros Asentamientos Humanos ----------
#
# Estas funciones arman las dos tablas del registro que usa sig_dcah():
#
#   dcah_productos  Ediciones: clave, titulo, año del titulo (`year`) y formato.
#                   Salen del servicio de productos del INEGI.
#   dcah_archivos   Los 33 archivos de cada edicion: una fila por año y entidad
#                   ("00" es todo el pais), con su ruta, el tamaño del zip
#                   (`bytes`) y el de los archivos de la capa, que son los que se
#                   descargan (`bytes_capa`). Las rutas salen de la ficha de cada
#                   producto, y los tamaños, del indice de cada zip, que se lee sin
#                   descargarlo.
#
# Se generan con el script data-raw/dcah.R; sig_dcah() no consulta el servicio.

# Consulta de los productos del programa (`prog` 3374) al servicio de productos del
# INEGI. Salvo el programa, es la de la Red Nacional de Caminos: el cuerpo que
# envia la pestaña "Descargas" de https://www.inegi.org.mx/programas/dcah/.
dcah_api_consulta <- function() {
  sub("\"prog\":\"3221\"", "\"prog\":\"3374\"", rnc_api_consulta(), fixed = TRUE)
}

# Lee una respuesta en JSON de los servicios de productos del INEGI y se detiene
# si no trae lo que se pidio. `parte` elige lo que se devuelve.
dcah_api_respuesta <- function(solicitud, parte) {
  respuesta <- inegi_ejecutar(solicitud)
  estado <- httr2::resp_status(respuesta)
  if (estado >= 400) {
    detener("El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " al consultar ", solicitud$url, ".")
  }
  contenido <- tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(respuesta, encoding = "UTF-8"), simplifyVector = FALSE),
    error = function(e) NULL
  )
  elegida <- if (is.list(contenido) && isTRUE(contenido$success)) parte(contenido)
  if (!is.list(elegida)) {
    detener(
      "El servicio de productos del INEGI no devolvi\u00f3 una respuesta v\u00e1lida",
      if (is.list(contenido) && is.character(contenido$message)) paste0(": ", contenido$message), "."
    )
  }
  elegida
}

# Año de la edicion, que es el del final del titulo ("Delimitacion de colonias y
# otros asentamientos humanos 2026"), o NA si el titulo tiene otra forma. No se usa
# la edicion del catalogo: la de 2023 dice 2024, el año en que se publico.
dcah_year_titulo <- function(titulo) {
  texto <- normalizar_texto(titulo)
  year <- sub("^delimitacion de colonias y otros asentamientos humanos ([0-9]{4})$", "\\1", texto)
  if (identical(year, texto)) NA_integer_ else as.integer(year)
}

# Tabla `dcah_productos`: las ediciones que lista el servicio. `year` queda en NA
# en un producto con otro titulo, para que el script se detenga y se revise.
dcah_registro_productos <- function(silencioso = FALSE) {
  solicitud <- httr2::req_body_raw(
    inegi_solicitud(marcogeo_api_url()), dcah_api_consulta(), type = "application/json"
  )
  mapas <- dcah_api_respuesta(solicitud, function(contenido) contenido$list$mapas)
  tabla <- data.frame(
    clave = vapply(mapas, function(mapa) as.character(mapa$key %||% NA), character(1)),
    titulo = vapply(mapas, function(mapa) mapa$titulo %||% "", character(1)),
    stringsAsFactors = FALSE
  )
  tabla$year <- vapply(tabla$titulo, dcah_year_titulo, integer(1), USE.NAMES = FALSE)
  tabla$formato <- rep("shp", nrow(tabla))
  tabla <- tabla[order(tabla$year, tabla$clave), ]
  rownames(tabla) <- NULL
  if (!silencioso) {
    message("Ediciones de la Delimitaci\u00f3n de Colonias en el servicio del INEGI: ", nrow(tabla), ".")
  }
  tabla
}

# Rutas de todos los archivos que lista la ficha de un producto, en cualquier
# nivel: el de todo el pais trae dentro ("hijos") los de las entidades.
dcah_ficha_rutas <- function(clave) {
  url <- inegi_url(paste0("/app/api/productos/interna_v2/ficha/datos?upc=", clave, "&lang=false"))
  archivos <- dcah_api_respuesta(inegi_solicitud(url), function(contenido) contenido$info$multiarchivos)
  rutas <- character()
  recorrer <- function(lista) {
    for (archivo in lista) {
      if (is.character(archivo$url) && nzchar(archivo$url)) {
        rutas <<- c(rutas, archivo$url)
      }
      recorrer(archivo$hijos)
    }
  }
  recorrer(archivos)
  unique(rutas)
}

# Entidad de cada ruta de una edicion: "01" a "32" en los archivos por entidad
# ("06_colima.zip"), "00" en el de todo el pais y NA en los demas. El de todo el
# pais es "00_integrado.zip" desde 2025; ahi, "<clave>_s.zip" es un paquete con los
# otros 34. En 2023 y 2024 no hay integrado, y "<clave>_s.zip" es la capa de todo
# el pais.
dcah_entidad_ruta <- function(rutas, clave) {
  nombres <- basename(rutas)
  por_entidad <- grepl("^(0[0-9]|[12][0-9]|3[0-2])_[^/]*[.]zip$", nombres)
  entidad <- ifelse(por_entidad, substr(nombres, 1, 2), NA_character_)
  if (!"00" %in% entidad) {
    entidad[nombres == paste0(clave, "_s.zip")] <- "00"
  }
  entidad
}

# Tabla `dcah_archivos` de las ediciones indicadas (filas de `dcah_productos`). De
# cada zip lee el indice, con una o dos solicitudes parciales. Se detiene si un
# archivo no trae la capa de su entidad.
dcah_registro_archivos <- function(productos, silencioso = FALSE) {
  filas <- list()
  # Archivos que el servidor envio completos por no atender la solicitud parcial:
  # no se conservan
  completos <- character()
  on.exit(unlink(completos), add = TRUE)
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    rutas <- dcah_ficha_rutas(producto$clave)
    entidad <- dcah_entidad_ruta(rutas, producto$clave)
    rutas <- rutas[!is.na(entidad)][order(entidad[!is.na(entidad)])]
    entidad <- sort(entidad[!is.na(entidad)])
    if (!silencioso) {
      message("Leyendo el \u00edndice de los ", length(rutas), " archivos de la edici\u00f3n ", producto$year, " ...")
    }
    for (j in seq_along(rutas)) {
      fuente <- zip_fuente_remota(rutas[j], tempfile("importinegi_", fileext = ".zip"))
      if (isTRUE(fuente$completa)) {
        completos <- c(completos, fuente$ruta)
      }
      partes <- usyv_archivos_capa(zip_fuente_indice(fuente), paste0(entidad[j], "as"))
      if (is.null(partes) || !all(c("shp", "shx", "dbf") %in% partes$extension)) {
        detener("El archivo ", rutas[j], " no trae completa la capa \"", entidad[j], "as\".")
      }
      filas[[length(filas) + 1]] <- data.frame(
        year = producto$year, entidad = entidad[j], ruta = rutas[j], bytes = fuente$tamano,
        bytes_capa = sum(partes$comprimido), stringsAsFactors = FALSE
      )
    }
  }
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      year = integer(), entidad = character(), ruta = character(), bytes = numeric(), bytes_capa = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  rownames(tabla) <- NULL
  tabla
}
