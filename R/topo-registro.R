# Registro de Topografia Base (TOPO) ----------------------------------------------------------
#
# sig_topo() usa cuatro tablas del registro:
#
#   topo_productos   Una fila por edicion y escala de los conjuntos de todo el pais. A mano se anotan el
#                    año (`year`), la escala y la clave del producto. Las funciones de abajo dan lo
#                    demas: `titulo` y `ruta`, del servicio de productos, y `bytes`, el tamaño del zip.
#   topo_capas       Una fila por capa de cada edicion, con los archivos que la forman (`archivo`,
#                    separados por comas si son varios) y su tamaño. Sale del indice de cada zip, que se
#                    lee sin descargarlo. No se anota nada a mano.
#   topo_entidades   Una fila por archivo de entidad. Ningun servicio los lista: la herramienta "Descarga
#                    del Conjunto Nacional" los da siempre en la misma direccion, y el INEGI los
#                    sustituye por los de una edicion mas reciente. La edicion (`year`) se lee en los
#                    metadatos que traen.
#   topo_nombres     El tema y la descripcion de cada capa, que se anotan a mano, en el orden de la
#                    viñeta.
#
# Lo que el INEGI publica de todo el pais en shapefile y la funcion no ofrece esta en
# data-raw/topo_omitidas.csv, que no va en el registro: con esa lista se reconoce lo que es nuevo. Las
# cartas sueltas, que son unas 13,000, no se revisan: cada una es una parte del conjunto de su escala.
#
# Se completan con el script data-raw/topo.R; sig_topo() no consulta el servicio.

# Productos de todo el pais en shapefile que lista el servicio en el programa de Topografia (3496). Una de
# sus capas es de Geologia: la descarga sig_geol() (ver geol_de_otro_programa()).
topo_registro_productos <- function(silencioso = FALSE) {
  tabla <- geol_api_a_tabla(usyv_api_mapas("3496", entidad = "00"))
  tabla <- tabla[tabla$nacional, c("clave", "titulo", "edicion", "ruta")]
  rownames(tabla) <- NULL
  if (!silencioso) {
    message("Productos de Topograf\u00eda de todo el pa\u00eds en shapefile en el servicio del INEGI: ", nrow(tabla), ".")
  }
  tabla
}

# Nombre de la capa a la que pertenece un archivo del INEGI, o NA si no sigue ninguna de estas formas:
#
#   presa_l            El nombre de la capa: la ultima letra es su geometria.
#   presa250_l         Escala 1:250 000.
#   curva_nivel_l_7    Una de las partes de una capa grande.
topo_nombre_capa <- function(archivo) {
  nombre <- sub("_[0-9]+$", "", tolower(archivo))
  nombre <- sub("250(_[alp])$", "\\1", nombre)
  nombre[!grepl("^[a-z]+(_[a-z]+)*_[alp]$", nombre)] <- NA_character_
  nombre
}

# Shapefiles que trae el zip de cada producto (filas de topo_registro_productos()), con su tamaño y la capa
# a la que pertenecen. De cada zip solo lee el indice, con una o dos solicitudes parciales; si el servidor
# no las atiende es un error, porque los zip pesan 13 GB. `interno` es TRUE en los que estan en un zip
# guardado dentro del producto, que sig_topo() no lee: de esos se anota el zip. Se detiene si a un shapefile
# le falta uno de sus archivos.
topo_registro_archivos <- function(productos, silencioso = FALSE) {
  if (!silencioso && nrow(productos) > 0) {
    message("Leyendo el \u00edndice de ", nrow(productos), " productos ...")
  }
  filas <- list()
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    fuente <- zip_fuente_remota(
      producto$ruta, tempfile("importinegi_", fileext = ".zip"), permitir_completo = FALSE
    )
    indice <- zip_fuente_indice(fuente)
    archivos <- basename(grep("[.]shp$", indice$nombre, value = TRUE, ignore.case = TRUE))
    for (archivo in unique(sub("[.]shp$", "", archivos, ignore.case = TRUE))) {
      partes <- usyv_archivos_capa(indice, archivo)
      if (!all(c("shp", "shx", "dbf") %in% partes$extension)) {
        detener("El archivo ", producto$ruta, " no trae completa la capa \"", archivo, "\".")
      }
      filas[[length(filas) + 1]] <- data.frame(
        clave = producto$clave, archivo = archivo, interno = FALSE, bytes = fuente$tamano,
        bytes_capa = sum(partes$comprimido), bytes_sin_comprimir = sum(partes$tamano), stringsAsFactors = FALSE
      )
    }
    # Los de 2023 se llaman "curva_nivel_l_1.zip" y "corriente_ag_L_1,zip.zip"
    for (j in grep("[.]zip$", indice$nombre, ignore.case = TRUE)) {
      filas[[length(filas) + 1]] <- data.frame(
        clave = producto$clave, archivo = sub("[.,]zip.*$", "", basename(indice$nombre[j]), ignore.case = TRUE),
        interno = TRUE, bytes = fuente$tamano, bytes_capa = indice$comprimido[j],
        bytes_sin_comprimir = indice$tamano[j], stringsAsFactors = FALSE
      )
    }
  }
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    tabla <- data.frame(
      clave = character(), archivo = character(), interno = logical(), bytes = numeric(), bytes_capa = numeric(),
      bytes_sin_comprimir = numeric(), stringsAsFactors = FALSE
    )
  }
  tabla$capa <- topo_nombre_capa(tabla$archivo)
  rownames(tabla) <- NULL
  tabla
}

# Archivos por entidad como estan hoy, a partir de las filas del registro: su tamaño y su edicion. Cada uno
# cuesta una solicitud, y otra si cambio de tamaño, para leer la edicion en sus metadatos (ver
# topo_year_metadatos()). `year` queda en NA si los metadatos no la dicen.
topo_registro_entidades <- function(entidades, silencioso = FALSE) {
  if (!silencioso && nrow(entidades) > 0) {
    message("Revisando los archivos de ", nrow(entidades), " entidades ...")
  }
  for (i in seq_len(nrow(entidades))) {
    if (i > 1) {
      topo_pausa(nrow(entidades))
    }
    fuente <- zip_fuente_remota(
      inegi_url(entidades$ruta[i]), tempfile("importinegi_", fileext = ".zip"), permitir_completo = FALSE
    )
    if (!isTRUE(fuente$tamano == entidades$bytes[i])) {
      entidades$bytes[i] <- fuente$tamano
      entidades$year[i] <- topo_year_metadatos(fuente)
    }
  }
  entidades
}

# Completa las tablas `topo_productos`, `topo_capas` y `topo_entidades` con lo que publica el INEGI: los
# productos del servicio (topo_registro_productos()), los archivos de cada zip (topo_registro_archivos()) y los
# de cada entidad (topo_registro_entidades()). `omitidas` es la lista de lo que la funcion no ofrece. Devuelve
# las tres tablas y, en `problemas`, lo que hay que resolver a mano antes de publicarlas: un producto o una
# capa que ya no esta, o que falta anotar.
topo_registro_completar <- function(productos, capas, nombres, omitidas, servicio, archivos, entidades) {
  problemas <- character()
  anotar <- function(texto, cuales) {
    if (length(cuales) > 0) {
      problemas <<- c(problemas, paste0(texto, ": ", paste(unique(cuales), collapse = "; "), "."))
    }
  }
  de_la_edicion <- function(tabla) {
    paste0(tabla$capa, " (", tabla$year, ", ", topo_nombrar_escala(tabla$escala), ")", recycle0 = TRUE)
  }

  # Productos
  fila <- match(productos$clave, servicio$clave)
  anotar("El servicio ya no lista estos productos", productos$clave[is.na(fila)])
  enteros <- omitidas$clave[omitidas$capa == ""]
  nuevos <- servicio[!servicio$clave %in% c(productos$clave, enteros), ]
  anotar(
    "Productos de todo el pais que faltan por anotar", paste0(nuevos$clave, " (", nuevos$titulo, ")", recycle0 = TRUE)
  )
  productos[c("titulo", "ruta")] <- servicio[fila, c("titulo", "ruta")]
  productos$formato <- "shp"
  productos$bytes <- archivos$bytes[match(productos$clave, archivos$clave)]
  productos <- productos[order(productos$escala, productos$year), ]
  rownames(productos) <- NULL

  # Capas: los archivos de cada una, en el orden de sus partes
  archivos <- archivos[archivos$clave %in% productos$clave, ]
  archivos[c("year", "escala")] <- productos[match(archivos$clave, productos$clave), c("year", "escala")]
  sin_nombre <- is.na(archivos$capa)
  anotar(
    "Archivos con un nombre que no corresponde a ninguna capa",
    paste0(archivos$archivo, " (producto ", archivos$clave, ")", recycle0 = TRUE)[sin_nombre]
  )
  archivos <- archivos[!sin_nombre, ]
  internos <- archivos[archivos$interno, ]
  omitida <- paste(internos$clave, internos$capa) %in% paste(omitidas$clave, omitidas$capa)
  anotar("Capas guardadas en un zip dentro del producto, que la funcion no lee", de_la_edicion(internos[!omitida, ]))
  archivos <- archivos[!archivos$interno, ]
  parte <- suppressWarnings(as.integer(sub("^.*_", "", archivos$archivo)))
  # "radix" ordena igual con cualquier idioma del sistema
  archivos <- archivos[order(archivos$escala, archivos$year, archivos$capa, parte, method = "radix"), ]
  grupo <- paste(archivos$escala, archivos$year, archivos$capa)
  reunidas <- archivos[!duplicated(grupo), c("year", "escala", "capa")]
  sumar <- function(columna) as.numeric(tapply(archivos[[columna]], factor(grupo, unique(grupo)), sum))
  reunidas$archivo <- as.character(tapply(archivos$archivo, factor(grupo, unique(grupo)), paste, collapse = ","))
  reunidas$bytes_capa <- sumar("bytes_capa")
  reunidas$bytes_sin_comprimir <- sumar("bytes_sin_comprimir")
  rownames(reunidas) <- NULL
  # Una capa esta en un archivo o en varias partes, numeradas desde 1
  completa <- vapply(strsplit(reunidas$archivo, ",", fixed = TRUE), function(partes) {
    numeros <- suppressWarnings(as.integer(sub("^.*_", "", partes)))
    if (length(partes) == 1) numeros %in% c(NA, 1L) else identical(numeros, seq_along(partes))
  }, logical(1))
  anotar("Capas a las que les falta una parte o les sobra un archivo", de_la_edicion(reunidas[!completa, ]))
  llave <- function(tabla) paste(tabla$year, tabla$escala, tabla$capa)
  anotar("Capas que ya no estan en su producto", de_la_edicion(capas[!llave(capas) %in% llave(reunidas), ]))
  anotar("Capas que faltan en topo_nombres.csv", setdiff(reunidas$capa, nombres$capa))
  anotar("Capas de topo_nombres.csv que ninguna edicion trae", setdiff(nombres$capa, reunidas$capa))

  # Archivos por entidad: todos tienen que ser de una misma edicion, y de una que se ofrece
  years <- unique(entidades$year)
  if (anyNA(years)) {
    anotar("Los metadatos de estas entidades no dicen de que edicion son", entidades$entidad[is.na(entidades$year)])
  } else if (length(years) > 1) {
    anotar(
      "Los archivos por entidad son de varias ediciones, como si el INEGI los estuviera cambiando",
      vapply(years, function(year) paste0(sum(entidades$year == year), " de ", year), character(1))
    )
  } else {
    ofrecida <- paste(entidades$year, entidades$escala) %in% paste(productos$year, productos$escala)
    anotar("Los archivos por entidad son de una edicion que falta en topo_productos.csv", years[!all(ofrecida)])
  }
  list(productos = productos, capas = reunidas, entidades = entidades, problemas = problemas)
}
