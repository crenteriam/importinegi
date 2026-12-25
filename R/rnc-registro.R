# Registro de la Red Nacional de Caminos -----------------------------------------
#
# Estas funciones arman las dos tablas del registro que usa sig_rnc():
#
#   rnc_productos  Ediciones de la Red Nacional de Caminos: clave, titulo,
#                  edicion, formato ("shp" o "gpkg"), ruta y bytes. Salen del
#                  servicio de productos del INEGI.
#   rnc_capas      Capas de cada edicion: una fila por año y capa, con el
#                  tamaño de su descarga (`bytes`, la suma de sus archivos
#                  comprimidos) y su tamaño sin comprimir. Salen del indice del
#                  zip de cada edicion, que se lee sin descargar el producto.
#                  En las ediciones en GeoPackage no se conoce el tamaño de
#                  cada capa: todas estan en un solo archivo.
#
# Se generan con el script data-raw/rnc.R; sig_rnc() no consulta el servicio.

# Consulta de los productos del programa Red Nacional de Caminos (`prog` 3221)
# al servicio de productos del INEGI, el mismo del Marco Geoestadistico (ver
# marcogeo_api_url()). Es el cuerpo que envia la pestaña "Descargas" de
# https://www.inegi.org.mx/programas/rnc/. Se escribe tal cual porque el
# servicio distingue los campos nulos de los vacios: con `tema`, `titg` y
# `esca` vacios responde "Parametros de consulta nulos".
rnc_api_consulta <- function() {
  paste0(
    "{\"enti\":\"\",\"muni\":\"\",\"loca\":\"\",\"tema\":null,\"titg\":null,\"esca\":null,\"form\":\"\",",
    "\"edic\":\"\",\"seri\":\"\",\"prog\":\"3221\",\"clave\":\"\",\"rango\":\"\",\"busc\":\"\",\"tipoB\":2,",
    "\"adv\":false,\"wordag\":\"\",\"mkeys\":\"\",\"mageo\":\"\",\"formIncl\":\"\",\"formExcl\":\"\",",
    "\"orden\":4,\"desc\":true,\"pag\":0,\"tam\":\"100\"}"
  )
}

# Convierte la lista de productos del servicio en una tabla con las ediciones
# de la Red Nacional de Caminos. El programa lista ademas 32 conjuntos de
# Carreteras y Vialidades Urbanas de 2008 y 2011, uno por entidad, que no son
# ediciones de la Red Nacional de Caminos.
rnc_api_a_tabla <- function(mapas) {
  filas <- lapply(mapas, function(mapa) {
    titulo <- mapa$titulo %||% ""
    if (!startsWith(normalizar_texto(titulo), "red nacional de caminos")) {
      return(NULL)
    }
    for (formato in mapa$formatos) {
      ruta <- formato$url$valor
      extension <- tolower(formato$extension %||% "")
      if (extension %in% c("shp", "gpkg") && is.character(ruta) && nzchar(ruta)) {
        return(data.frame(
          clave = as.character(mapa$key %||% NA),
          titulo = titulo,
          edicion = suppressWarnings(as.integer(mapa$edicion %||% NA)),
          formato = extension,
          ruta = ruta,
          stringsAsFactors = FALSE
        ))
      }
    }
    NULL
  })
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      clave = character(), titulo = character(), edicion = integer(), formato = character(),
      ruta = character(), stringsAsFactors = FALSE
    ))
  }
  tabla <- tabla[order(tabla$edicion, tabla$clave), ]
  rownames(tabla) <- NULL
  tabla
}

# Ediciones de la Red Nacional de Caminos que lista el servicio del INEGI.
rnc_api_productos <- function() {
  solicitud <- httr2::req_body_raw(
    inegi_solicitud(marcogeo_api_url()), rnc_api_consulta(), type = "application/json"
  )
  respuesta <- inegi_ejecutar(solicitud)
  estado <- httr2::resp_status(respuesta)
  if (estado >= 400) {
    detener("El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " al consultar ", marcogeo_api_url(), ".")
  }
  contenido <- tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(respuesta, encoding = "UTF-8"), simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!is.list(contenido) || !isTRUE(contenido$success) || !is.list(contenido$list$mapas)) {
    detener(
      "El servicio de productos del INEGI no devolvi\u00f3 una lista v\u00e1lida",
      if (is.list(contenido) && is.character(contenido$message)) paste0(": ", contenido$message), "."
    )
  }
  if (length(contenido$list$mapas) >= 100) {
    detener(
      "El servicio de productos del INEGI devolvi\u00f3 ", length(contenido$list$mapas), " productos, ",
      "el m\u00e1ximo de la consulta: puede haber m\u00e1s. Hay que ampliar la consulta en rnc_api_consulta()."
    )
  }
  rnc_api_a_tabla(contenido$list$mapas)
}

# Tabla `rnc_productos`: las ediciones del servicio con su tamaño exacto (el
# servicio lo da redondeado: "686.52 MB"). `bytes` queda en NA si la direccion
# de un producto no responde con un zip.
rnc_registro_productos <- function(silencioso = FALSE) {
  tabla <- rnc_api_productos()
  if (!silencioso) {
    message("Ediciones de la Red Nacional de Caminos en el servicio del INEGI: ", nrow(tabla), ".")
  }
  tabla$bytes <- vapply(tabla$ruta, marcogeo_sondear, numeric(1), USE.NAMES = FALSE)
  tabla
}

# Tabla `rnc_capas` de los productos indicados (filas de `rnc_productos`). De
# cada edicion en shapefile lee el indice de su zip y, si las capas estan en
# un zip interno, el de ese zip: dos o tres solicitudes parciales por edicion.
# En las ediciones en GeoPackage lista las capas del vocabulario, sin tamaño.
rnc_registro_capas <- function(productos, silencioso = FALSE) {
  vocabulario <- rnc_vocabulario()
  filas <- list()
  # Productos que el servidor envio completos por no atender la solicitud
  # parcial: no se conservan
  completos <- character()
  on.exit(unlink(completos), add = TRUE)
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    if (!silencioso) {
      message("Leyendo el \u00edndice de la edici\u00f3n ", producto$edicion, " ...")
    }
    if (producto$formato != "shp") {
      filas[[length(filas) + 1]] <- data.frame(
        year = producto$edicion, capa = vocabulario$capa, bytes = NA_real_, bytes_sin_comprimir = NA_real_,
        stringsAsFactors = FALSE
      )
      next
    }
    fuente <- zip_fuente_remota(producto$ruta, tempfile("importinegi_", fileext = ".zip"))
    if (isTRUE(fuente$completa)) {
      completos <- c(completos, fuente$ruta)
    }
    for (capa in vocabulario$capa) {
      partes <- rnc_ubicar(fuente, capa, exigir = FALSE)
      if (is.null(partes)) {
        next
      }
      filas[[length(filas) + 1]] <- data.frame(
        year = producto$edicion, capa = capa, bytes = sum(partes$comprimido),
        bytes_sin_comprimir = sum(partes$tamano), stringsAsFactors = FALSE
      )
    }
  }
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      year = integer(), capa = character(), bytes = numeric(), bytes_sin_comprimir = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  rownames(tabla) <- NULL
  tabla
}
