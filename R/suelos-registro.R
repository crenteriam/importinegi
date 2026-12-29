# Registro de Suelos (SUE) --------------------------------------------------------------
#
# sig_suelos() usa dos tablas del registro:
#
#   suelos_ediciones  Una fila por serie: `year` y `hasta`, el primer y el ultimo año de
#                     su periodo; `base`, como se nombra ("serie III", "erosión"); su
#                     titulo y su formato. Se edita a mano: el periodo sale de los
#                     diccionarios y de los metadatos del INEGI, no de su servicio de
#                     productos. Si dan dos años de inicio (serie I y erosion), es el
#                     mas antiguo.
#   suelos_capas      Una fila por capa. A mano se anota lo que ningun servicio dice: la
#                     serie y la capa (`year` y `capa`), el producto que la trae (`clave`),
#                     el nombre de su archivo en el zip, sin extension (`archivo`), y su
#                     `proyeccion`, solo si el archivo no la declara. Las funciones de
#                     abajo dan lo demas: `titulo`, `edicion` y `ruta`, del servicio de
#                     productos; `bytes`, el tamaño del zip, y `bytes_capa` y
#                     `bytes_sin_comprimir`, los de los archivos de la capa, que son los que
#                     se descargan, del indice de cada zip, que se lee sin descargarlo.
#
# Se completan con el script data-raw/suelos.R; sig_suelos() no consulta el servicio.

# Convierte la lista de productos del servicio en una tabla con los que tienen capas de
# todo el pais a escala 1:250 000, en shapefile. Quedan fuera las cartas, que cubren una
# parte del pais; el raster de formas del terreno, y la escala 1:1 000 000 (decision del
# autor, 28-dic-2026).
suelos_api_a_tabla <- function(mapas) {
  filas <- lapply(mapas, function(mapa) {
    escala <- gsub(" ", "", mapa$escala %||% "", fixed = TRUE)
    if (!identical(mapa$entidad, "Estados Unidos Mexicanos") || escala != "1:250000") {
      return(NULL)
    }
    for (formato in mapa$formatos) {
      ruta <- formato$url$valor
      if (identical(tolower(formato$extension %||% ""), "shp") && is.character(ruta) && nzchar(ruta)) {
        return(data.frame(
          clave = as.character(mapa$key %||% NA),
          titulo = mapa$titulo %||% "",
          edicion = suppressWarnings(as.integer(mapa$edicion %||% NA)),
          # Las carpetas "serie II" y "serie III" tienen un espacio
          ruta = gsub(" ", "%20", ruta, fixed = TRUE),
          stringsAsFactors = FALSE
        ))
      }
    }
    NULL
  })
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      clave = character(), titulo = character(), edicion = integer(), ruta = character(), stringsAsFactors = FALSE
    ))
  }
  tabla <- tabla[order(tabla$clave), ]
  rownames(tabla) <- NULL
  tabla
}

# Productos de todo el pais que lista el servicio (programa 3460).
suelos_registro_productos <- function(silencioso = FALSE) {
  tabla <- suelos_api_a_tabla(usyv_api_mapas("3460"))
  if (!silencioso) {
    message("Productos de Suelos de todo el pa\u00eds en el servicio del INEGI: ", nrow(tabla), ".")
  }
  tabla
}

# Capas que trae el zip de cada producto (filas de suelos_registro_productos()): una fila
# por shapefile, con su tamaño y con `declara`, TRUE si tiene el archivo .prj, que declara
# la proyeccion. De cada zip lee el indice, con una o dos solicitudes parciales. Se detiene
# si a un shapefile le falta uno de sus archivos.
suelos_registro_archivos <- function(productos, silencioso = FALSE) {
  filas <- list()
  # Productos que el servidor envio completos por no atender la solicitud parcial: no se
  # conservan
  completos <- character()
  on.exit(unlink(completos), add = TRUE)
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    if (!silencioso) {
      message("Leyendo el \u00edndice de ", producto$titulo, " ...")
    }
    fuente <- zip_fuente_remota(producto$ruta, tempfile("importinegi_", fileext = ".zip"))
    if (isTRUE(fuente$completa)) {
      completos <- c(completos, fuente$ruta)
    }
    indice <- zip_fuente_indice(fuente)
    archivos <- basename(grep("[.]shp$", indice$nombre, value = TRUE, ignore.case = TRUE))
    for (archivo in unique(sub("[.]shp$", "", archivos, ignore.case = TRUE))) {
      partes <- usyv_archivos_capa(indice, archivo)
      if (!all(c("shp", "shx", "dbf") %in% partes$extension)) {
        detener("El archivo ", producto$ruta, " no trae completa la capa \"", archivo, "\".")
      }
      filas[[length(filas) + 1]] <- data.frame(
        clave = producto$clave, archivo = archivo, declara = "prj" %in% partes$extension, bytes = fuente$tamano,
        bytes_capa = sum(partes$comprimido), bytes_sin_comprimir = sum(partes$tamano), stringsAsFactors = FALSE
      )
    }
  }
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      clave = character(), archivo = character(), declara = logical(), bytes = numeric(), bytes_capa = numeric(),
      bytes_sin_comprimir = numeric(), stringsAsFactors = FALSE
    ))
  }
  rownames(tabla) <- NULL
  tabla
}

# Completa la tabla `suelos_capas` con lo que publica el INEGI: los productos del servicio
# (suelos_registro_productos()) y las capas de cada zip (suelos_registro_archivos()).
# Devuelve la tabla y, en el atributo "problemas", lo que hay que resolver a mano antes de
# publicarla: una capa que ya no esta, una que falta anotar o una proyeccion que sobra o
# falta.
suelos_registro_completar <- function(capas, productos, archivos) {
  llave <- function(tabla) paste(tabla$clave, tolower(tabla$archivo))
  nombrar <- function(tabla) paste0(tabla$archivo, " (producto ", tabla$clave, ")", collapse = "; ")
  producto <- match(capas$clave, productos$clave)
  archivo <- match(llave(capas), llave(archivos))
  problemas <- character()
  if (anyNA(producto)) {
    problemas <- c(problemas, paste0(
      "El servicio ya no lista estos productos: ", paste(unique(capas$clave[is.na(producto)]), collapse = ", "), "."
    ))
  }
  perdidas <- !is.na(producto) & is.na(archivo)
  if (any(perdidas)) {
    problemas <- c(problemas, paste0("Capas que ya no estan en su producto: ", nombrar(capas[perdidas, ]), "."))
  }
  nuevas <- !llave(archivos) %in% llave(capas)
  if (any(nuevas)) {
    problemas <- c(problemas, paste0("Capas del INEGI que faltan por anotar: ", nombrar(archivos[nuevas, ]), "."))
  }
  declara <- archivos$declara[archivo]
  sin_proyeccion <- !is.na(archivo) & !declara & !nzchar(capas$proyeccion)
  if (any(sin_proyeccion)) {
    problemas <- c(problemas, paste0(
      "Capas cuyo archivo no declara la proyeccion, sin `proyeccion`: ", nombrar(capas[sin_proyeccion, ]), "."
    ))
  }
  sobra <- !is.na(archivo) & declara & nzchar(capas$proyeccion)
  if (any(sobra)) {
    problemas <- c(problemas, paste0(
      "Capas cuyo archivo ya declara la proyeccion, con `proyeccion`: ", nombrar(capas[sobra, ]), "."
    ))
  }
  capas[c("titulo", "edicion", "ruta")] <- productos[producto, c("titulo", "edicion", "ruta")]
  tamanos <- c("bytes", "bytes_capa", "bytes_sin_comprimir")
  capas[tamanos] <- archivos[archivo, tamanos]
  capas <- capas[order(capas$year, match(capas$capa, suelos_vocabulario())), ]
  rownames(capas) <- NULL
  attr(capas, "problemas") <- problemas
  capas
}
