# Registro de Geologia y Fisiografia (GEOL) -------------------------------------------------
#
# sig_geol() usa dos tablas del registro:
#
#   geol_capas    Una fila por capa y edicion. A mano se anota lo que ningun servicio dice: el
#                 nombre de la capa (`capa`), su tema (`base`), su descripcion, el producto que
#                 la trae (`clave`) y el nombre de su archivo en el zip, sin extension
#                 (`archivo`). Las funciones de abajo dan lo demas: `titulo`, `edicion` y `ruta`,
#                 del servicio de productos; `bytes`, el tamaño del zip, y `bytes_capa` y
#                 `bytes_sin_comprimir`, los de los archivos de la capa, que son los que se
#                 descargan, del indice de cada zip, que se lee sin descargarlo.
#                 Las tres capas de la carta geologica no tienen un producto propio: sus tamaños
#                 son la suma de las cartas; `archivo` es la terminacion del nombre de su archivo
#                 en cada una, y `edicion`, el primer año de su periodo, que se anota a mano.
#   geol_cartas   Una fila por carta a escala 1:250 000. A mano se anotan la clave de la carta
#                 (`carta`), su nombre, el producto que la trae (`clave`) y las entidades que
#                 cubre (`entidades`), que salen de cruzarla con los poligonos de sig_mg(): la
#                 lista que da el servicio esta mal en ocho. El nombre de sus archivos
#                 (`archivo`) y su zona UTM (`proyeccion`) salen de la clave: los de "E14-2"
#                 empiezan con "e1402", y su zona es la 14. Lo demas, como en la otra tabla; hay
#                 una columna con el tamaño de cada capa, vacia si la carta no la trae.
#
# Lo que el INEGI publica en shapefile y la funcion no ofrece esta en data-raw/geol_omitidas.csv,
# que no va en el registro: con esa lista se reconoce lo que es nuevo.
#
# Una capa esta en otro programa: las rocas de todo el pais (ver geol_de_otro_programa()).
#
# Se completan con el script data-raw/geol.R; sig_geol() no consulta el servicio.

# Convierte la lista de productos del servicio en una tabla con los que se publican en
# shapefile: los de todo el pais (`nacional`) y las cartas a escala 1:250 000. Quedan fuera los
# mapas en PDF, que son nueve de cada diez.
geol_api_a_tabla <- function(mapas) {
  filas <- lapply(mapas, function(mapa) {
    for (formato in mapa$formatos) {
      ruta <- formato$url$valor
      if (identical(tolower(formato$extension %||% ""), "shp") && is.character(ruta) && nzchar(ruta)) {
        return(data.frame(
          clave = as.character(mapa$key %||% NA),
          # El servicio da algunos titulos con un espacio al final
          titulo = trimws(mapa$titulo %||% ""),
          nacional = identical(mapa$entidad, "Estados Unidos Mexicanos"),
          edicion = suppressWarnings(as.integer(mapa$edicion %||% NA)),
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
      clave = character(), titulo = character(), nacional = logical(), edicion = integer(), ruta = character(),
      stringsAsFactors = FALSE
    ))
  }
  tabla <- tabla[order(!tabla$nacional, tabla$clave), ]
  rownames(tabla) <- NULL
  tabla
}

# Productos de Geologia que el INEGI lista en otro programa. Las rocas a escala 1:1 000 000 estan en
# Topografia (3496), como una capa mas de la serie topografica de esa escala y con su edicion, la de
# 2000. Sus propios metadatos dicen que son parte del continuo geologico de 2002, el mismo de las
# fallas y de las minas: esa es la `edicion` que se anota aqui.
geol_de_otro_programa <- function() {
  data.frame(clave = "702825267827", programa = "3496", edicion = 2002L, stringsAsFactors = FALSE)
}

# Productos en shapefile que lista el servicio: los del programa (3459) y los que estan en otro.
geol_registro_productos <- function(silencioso = FALSE) {
  tabla <- geol_api_a_tabla(usyv_api_mapas("3459"))
  ajenos <- geol_de_otro_programa()
  for (programa in unique(ajenos$programa)) {
    otra <- geol_api_a_tabla(usyv_api_mapas(programa, entidad = "00"))
    otra <- otra[otra$clave %in% ajenos$clave[ajenos$programa == programa], ]
    otra$edicion <- ajenos$edicion[match(otra$clave, ajenos$clave)]
    tabla <- rbind(tabla, otra)
  }
  tabla <- tabla[order(!tabla$nacional, tabla$clave), ]
  rownames(tabla) <- NULL
  if (!silencioso) {
    message(
      "Productos de Geolog\u00eda y Fisiograf\u00eda en shapefile en el servicio del INEGI: ", sum(tabla$nacional),
      " de todo el pa\u00eds y ", sum(!tabla$nacional), " cartas."
    )
  }
  tabla
}

# Capas que trae el zip de cada producto (filas de geol_registro_productos()): una fila por
# shapefile, con su tamaño. De cada zip lee el indice, y el del zip que guarda dentro, con pocas
# solicitudes parciales. Se detiene si a un shapefile le falta uno de sus archivos.
geol_registro_archivos <- function(productos, silencioso = FALSE) {
  if (!silencioso && nrow(productos) > 0) {
    message("Leyendo el \u00edndice de ", nrow(productos), " productos ...")
  }
  filas <- list()
  # Productos que el servidor envio completos por no atender la solicitud parcial: no se
  # conservan
  completos <- character()
  on.exit(unlink(completos), add = TRUE)
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    fuente <- zip_fuente_remota(producto$ruta, tempfile("importinegi_", fileext = ".zip"))
    if (isTRUE(fuente$completa)) {
      completos <- c(completos, fuente$ruta)
    }
    for (indice in geol_indices(fuente)) {
      archivos <- basename(grep("[.]shp$", indice$nombre, value = TRUE, ignore.case = TRUE))
      for (archivo in unique(sub("[.]shp$", "", archivos, ignore.case = TRUE))) {
        partes <- usyv_archivos_capa(indice, archivo)
        if (!all(c("shp", "shx", "dbf") %in% partes$extension)) {
          detener("El archivo ", producto$ruta, " no trae completa la capa \"", archivo, "\".")
        }
        filas[[length(filas) + 1]] <- data.frame(
          clave = producto$clave, archivo = archivo, bytes = fuente$tamano, bytes_capa = sum(partes$comprimido),
          bytes_sin_comprimir = sum(partes$tamano), stringsAsFactors = FALSE
        )
      }
    }
  }
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      clave = character(), archivo = character(), bytes = numeric(), bytes_capa = numeric(),
      bytes_sin_comprimir = numeric(), stringsAsFactors = FALSE
    ))
  }
  rownames(tabla) <- NULL
  tabla
}

# Producto y archivo de una capa, para comparar las tablas.
geol_llave <- function(clave, archivo) {
  paste(clave, tolower(archivo), recycle0 = TRUE)
}

# Completa las tablas `geol_capas` y `geol_cartas` con lo que publica el INEGI: los productos del
# servicio (geol_registro_productos()) y las capas de cada zip (geol_registro_archivos()).
# `omitidas` es la lista de lo que la funcion no ofrece. Devuelve las dos tablas y, en
# `problemas`, lo que hay que resolver a mano antes de publicarlas: un producto o una capa que ya
# no esta, o que falta anotar.
geol_registro_completar <- function(capas, cartas, omitidas, productos, archivos) {
  problemas <- character()
  anotar <- function(texto, cuales) {
    if (length(cuales) > 0) {
      problemas <<- c(problemas, paste0(texto, ": ", paste(unique(cuales), collapse = "; "), "."))
    }
  }
  nombrar <- function(tabla) paste0(tabla$archivo, " (producto ", tabla$clave, ")", recycle0 = TRUE)
  nombrar_productos <- function(tabla) paste0(tabla$clave, " (", tabla$titulo, ")", recycle0 = TRUE)
  enteros <- omitidas$clave[omitidas$archivo == ""]
  llaves <- geol_llave(archivos$clave, archivos$archivo)
  tamanos <- c("bytes", "bytes_capa", "bytes_sin_comprimir")

  # Capas de todo el pais
  nacional <- capas$cobertura == "nacional"
  propias <- capas[nacional, ]
  producto <- match(propias$clave, productos$clave)
  archivo <- match(geol_llave(propias$clave, propias$archivo), llaves)
  anotar("El servicio ya no lista estos productos", propias$clave[is.na(producto)])
  anotar("Capas que ya no estan en su producto", nombrar(propias[!is.na(producto) & is.na(archivo), ]))
  nuevos <- productos[productos$nacional & !productos$clave %in% c(propias$clave, enteros), ]
  anotar("Productos de todo el pais que faltan por anotar", nombrar_productos(nuevos))
  conocidas <- geol_llave(c(propias$clave, omitidas$clave), c(propias$archivo, omitidas$archivo))
  nuevas <- archivos[archivos$clave %in% propias$clave & !llaves %in% conocidas, ]
  anotar("Capas del INEGI que faltan por anotar", nombrar(nuevas))
  propias[c("titulo", "edicion", "ruta")] <- productos[producto, c("titulo", "edicion", "ruta")]
  propias[tamanos] <- archivos[archivo, tamanos]
  capas[nacional, ] <- propias

  # Cartas
  numero <- as.integer(sub("^.*-", "", cartas$carta))
  hoja <- sub("-.*$", "", cartas$carta)
  cartas$archivo <- sprintf("%s%02d", tolower(hoja), numero)
  cartas$proyeccion <- paste0("EPSG:267", substr(hoja, 2, 3))
  producto <- match(cartas$clave, productos$clave)
  anotar("El servicio ya no lista estas cartas", paste0(cartas$carta, " (", cartas$clave, ")")[is.na(producto)])
  nuevos <- productos[!productos$nacional & !productos$clave %in% c(cartas$clave, enteros), ]
  anotar("Cartas que faltan por anotar", nombrar_productos(nuevos))
  cartas[c("edicion", "ruta")] <- productos[producto, c("edicion", "ruta")]
  cartas$bytes <- archivos$bytes[match(cartas$clave, archivos$clave)]
  conocidas <- character()
  for (i in which(!nacional)) {
    propias <- geol_llave(cartas$clave, paste0(cartas$archivo, capas$archivo[i]))
    conocidas <- c(conocidas, propias)
    fila <- match(propias, llaves)
    if (all(is.na(fila))) {
      anotar("Ninguna carta trae la capa", capas$capa[i])
    }
    cartas[[paste0("bytes_", capas$capa[i])]] <- archivos$bytes_capa[fila]
    capas$bytes[i] <- sum(cartas$bytes)
    capas[i, tamanos[-1]] <- lapply(archivos[fila, tamanos[-1]], sum, na.rm = TRUE)
  }
  # Un archivo con el nombre de otra carta, o una capa que la funcion no conoce
  ajenas <- archivos[archivos$clave %in% cartas$clave & !llaves %in% conocidas, ]
  anotar("Archivos de una carta que no se llaman como ella", nombrar(ajenas))
  # Todas traen las rocas: son la carta
  sin_rocas <- !is.na(producto) & is.na(cartas$bytes_rocas)
  anotar("Cartas sin la capa de rocas", cartas$carta[sin_rocas])
  cartas <- cartas[order(hoja, numero), ]
  rownames(cartas) <- NULL
  list(capas = capas, cartas = cartas, problemas = problemas)
}
