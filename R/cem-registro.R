# Registro del Continuo de Elevaciones Mexicano (CEM) ----------------------------
#
# Estas funciones arman la tabla `cem_archivos` del registro que usa sig_cem(): una
# fila por version (`year`), resolucion, entidad ("00" es todo el pais) y parte, con la
# ruta del archivo, su tamaño (`bytes`) y el de los archivos de la capa, que son los que
# se descargan (`bytes_capa`; vacio si el INEGI lo publica en partes, que se descargan
# enteras).
#
# La lista sale de los servicios de la aplicacion con que el INEGI entrega el CEM,
# https://www.inegi.org.mx/app/geo2/elevacionesmex/, y los tamaños, del indice de cada
# zip, que se lee sin descargarlo. La otra tabla, `cem_productos`, se edita a mano: los
# servicios no dicen el año de cada version ni como son sus capas.
#
# Se genera con el script data-raw/cem.R; sig_cem() no consulta los servicios.

# Consulta un servicio de la aplicacion ("versiones", "resoluciones?version=1"...) y
# devuelve la lista que trae en JSON. Cuando no reconoce lo que se le pide responde con
# el codigo 200 y nada, o con una lista vacia.
cem_api <- function(consulta) {
  url <- inegi_url(paste0("/app/geo2/elevacionesmex/api/", consulta))
  respuesta <- inegi_ejecutar(inegi_solicitud(url))
  estado <- httr2::resp_status(respuesta)
  if (estado >= 400) {
    detener("El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " al consultar ", url, ".")
  }
  contenido <- tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(respuesta, encoding = "UTF-8"), simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!is.list(contenido)) {
    detener("El servicio del Continuo de Elevaciones Mexicano no devolvi\u00f3 una respuesta v\u00e1lida: ", url, ".")
  }
  contenido
}

# Versiones y resoluciones que publica el INEGI: una fila por cada par, con el numero que
# la version tiene en los servicios (`id`).
cem_registro_versiones <- function() {
  filas <- lapply(cem_api("versiones"), function(version) {
    resoluciones <- cem_api(paste0("resoluciones?version=", version$id))
    data.frame(
      id = rep(as.integer(version$id), length(resoluciones)),
      version = rep(as.character(version$version), length(resoluciones)),
      resolucion = vapply(resoluciones, function(una) as.integer(una$opcion), integer(1)),
      stringsAsFactors = FALSE
    )
  })
  tabla <- do.call(rbind, filas)
  if (is.null(tabla) || nrow(tabla) == 0) {
    detener("El servicio del Continuo de Elevaciones Mexicano no lista ninguna versi\u00f3n.")
  }
  tabla <- tabla[order(as.numeric(tabla$version), tabla$resolucion), ]
  rownames(tabla) <- NULL
  tabla
}

# Claves de las entidades de una version: "01" a "32", y "00", que es todo el pais.
cem_api_entidades <- function(id) {
  entidades <- cem_api(paste0("nacional?version=", id))
  sort(vapply(entidades, function(una) as.character(una$clave), character(1)))
}

# Rutas del archivo de una entidad, en el orden de sus partes, o ninguna si no se publica.
# El INEGI ofrece algunos archivos de todo el pais completos y en partes (".zip.001",
# ".zip.002"...): basta el completo.
cem_api_rutas <- function(id, resolucion, entidad) {
  archivos <- cem_api(paste0("archivo?version=", id, "&opcion=", resolucion, "&clave=", entidad))
  nombres <- vapply(archivos, function(archivo) archivo$nom_archivo %||% "", character(1))
  bases <- vapply(archivos, function(archivo) archivo$url_archivo %||% "", character(1))
  completo <- grepl("[.]zip$", nombres)
  parte <- suppressWarnings(as.integer(sub("^.*[.]zip[.]([0-9]{3})$", "\\1", nombres)))
  elegidos <- if (any(completo)) which(completo) else order(parte)
  if (
    any(completo) && sum(completo) > 1 ||
      !any(completo) && !identical(parte[elegidos], seq_along(nombres)) ||
      !all(startsWith(bases[elegidos], "https://www.inegi.org.mx/"))
  ) {
    detener(
      "El INEGI cambi\u00f3 la forma de publicar el archivo de la entidad ", entidad, " a ", resolucion, " metros: ",
      paste0(bases, nombres, collapse = ", "), "."
    )
  }
  paste0(sub("^https://www[.]inegi[.]org[.]mx", "", bases), "res=", resolucion, "&file=", nombres)[elegidos]
}

# Indice de un zip que el INEGI publica en partes, a partir de la fuente de cada una (ver
# zip_fuente_remota()). Las partes son un solo zip cortado: las posiciones del indice son
# las del archivo completo.
cem_indice_partes <- function(fuentes) {
  largos <- vapply(fuentes, function(fuente) fuente$tamano, numeric(1))
  inicios <- cumsum(c(0, largos))[seq_along(largos)]
  leer <- function(desde, cuantos) {
    bytes <- raw()
    for (i in seq_along(fuentes)) {
      de <- max(desde, inicios[i])
      a <- min(desde + cuantos, inicios[i] + largos[i])
      if (a > de) {
        bytes <- c(bytes, zip_fuente_leer(fuentes[[i]], de - inicios[i], a - de))
      }
    }
    bytes
  }
  total <- sum(largos)
  cuantos <- min(total, zip_tamano_cola())
  zip_indice_interpretar(leer(total - cuantos, cuantos), total, leer)
}

# Tabla `cem_archivos` de las versiones indicadas (filas de `cem_productos`). `versiones`
# es lo que devuelve cem_registro_versiones(). De cada archivo lee el indice, con una o dos
# solicitudes parciales. Se detiene si uno no trae el raster en el formato de su version.
#
# El archivo de todo el pais solo se incluye si R lo puede abrir: el paquete extrae
# archivos de menos de 4 GB, comprimidos con Deflate. Los de 15 y 30 metros no lo son.
cem_registro_archivos <- function(productos, versiones, silencioso = FALSE) {
  filas <- list()
  # Archivos que el servidor envio completos por no atender la solicitud parcial: no se
  # conservan
  completos <- character()
  on.exit(unlink(completos), add = TRUE)
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    id <- versiones$id[versiones$version == producto$version & versiones$resolucion == producto$resolucion]
    que <- paste0("la versi\u00f3n ", producto$version, " a ", producto$resolucion, " metros")
    if (!silencioso) {
      message("Leyendo el \u00edndice de los archivos de ", que, " ...")
    }
    for (entidad in cem_api_entidades(id)) {
      rutas <- cem_api_rutas(id, producto$resolucion, entidad)
      if (length(rutas) == 0) {
        next
      }
      fuentes <- lapply(rutas, function(ruta) zip_fuente_remota(ruta, tempfile("importinegi_", fileext = ".zip")))
      enteros <- vapply(fuentes, function(fuente) isTRUE(fuente$completa), logical(1))
      completos <- c(completos, vapply(fuentes[enteros], function(fuente) fuente$ruta, character(1)))
      indice <- if (length(fuentes) > 1) cem_indice_partes(fuentes) else zip_fuente_indice(fuentes[[1]])
      capa <- cem_partes(indice)
      if (is.null(capa) || capa$extension[1] != producto$formato) {
        detener("El archivo ", rutas[1], " no trae un r\u00e1ster en formato ", producto$formato, ".")
      }
      if (entidad == "00" && (any(capa$tamano >= 4294967295) || !all(capa$metodo %in% c(0, 8)))) {
        if (!silencioso) {
          message(
            "  Sin el archivo de todo el pa\u00eds, que R no puede abrir: su capa pesa ",
            tamano_texto(sum(capa$tamano)), " y usa el m\u00e9todo de compresi\u00f3n ", zip_metodo(capa$metodo[1]), "."
          )
        }
        next
      }
      filas[[length(filas) + 1]] <- data.frame(
        year = producto$year, resolucion = producto$resolucion, entidad = entidad, parte = seq_along(rutas),
        ruta = rutas, bytes = vapply(fuentes, function(fuente) fuente$tamano, numeric(1)),
        bytes_capa = if (length(rutas) > 1) NA_real_ else sum(capa$comprimido), stringsAsFactors = FALSE
      )
    }
  }
  tabla <- do.call(rbind, filas)
  rownames(tabla) <- NULL
  tabla
}
