# Red Nacional de Caminos: ediciones, capas, descarga y lectura -----------------
#
# El INEGI publica una edicion por año, para todo el pais, cada una en un solo
# archivo zip con todas sus capas. Las ediciones estan en la tabla
# `rnc_productos` del registro y sus capas, con el tamaño de cada una, en
# `rnc_capas`; las dos se generan con data-raw/rnc.R.
#
#   Shapefile (de 2014 a 2024). El producto pesa de 152 a 687 MB, y la red vial
#       es entre 79 % y 89 % de ese peso. Cada archivo de cada capa esta
#       comprimido por separado, asi que de un producto se descargan solo los
#       archivos de la capa pedida, con solicitudes parciales (ver "Fuentes" en
#       utils-zip-remoto.R). Las capas no siempre estan en el mismo lugar: en
#       2014, en dos carpetas, una con el nombre en la pagina de codigos de DOS
#       y con mayusculas distintas en los archivos de una misma capa; en 2016
#       y en 2022, dentro de un zip guardado sin comprimir. Por eso los
#       archivos se buscan por su nombre, sin distinguir mayusculas, y se
#       guardan con un nombre propio.
#   GeoPackage (2025 y 2026). Todas las capas estan en un solo archivo comprimido: se
#       descarga el producto completo y se conserva el GeoPackage.
#
# La funcion devuelve cada capa como la publica el INEGI: no cambia los nombres
# de las columnas, la geometria ni las coordenadas. Convierte en NA el texto
# "NULL", como todo el paquete, y las marcas de marcas_no_aplica(); "N/D" se
# conserva como texto.

# Capas ------------------------------------------------------------------------------

# Vocabulario de `capa`: los nombres del INEGI. `tabla` indica las capas sin
# geometria.
rnc_vocabulario <- function() {
  data.frame(
    capa = c(
      "red_vial", "union", "transbordador", "maniobra_prohibida", "estructura", "puente", "plaza_cobro",
      "poste_de_referencia", "localidad", "sitio_de_interes", "tarifas", "tred_localidad",
      "tred_sitio_de_interes"
    ),
    tabla = rep(c(FALSE, TRUE), c(10, 3)),
    stringsAsFactors = FALSE
  )
}

# Nombre con que el INEGI guarda una capa cuando no es el del vocabulario: en
# el GeoPackage (2025 y 2026), la capa de uniones se llama "union_p".
rnc_nombres_inegi <- function(capa) {
  c(capa, if (capa == "union") "union_p")
}

# Valores que el INEGI usa en lugar de un dato y que se devuelven como NA:
# "N/A" (no aplicable), tambien escrito con palabras. "N/D" (no disponible)
# se conserva como texto.
rnc_marcas <- function() {
  marcas_no_aplica()
}

# Descargas a partir de las cuales se avisa antes de empezar.
rnc_limite_aviso <- function() {
  50 * 1024^2
}

# Texto para comparar nombres de capas: sin mayusculas, acentos, espacios ni
# guiones bajos.
rnc_normalizar <- function(texto) {
  gsub(" ", "", normalizar_texto(texto), fixed = TRUE)
}

# Ediciones --------------------------------------------------------------------------

# Una fila por edicion, de la mas antigua a la mas reciente.
rnc_ediciones <- function() {
  ediciones <- registro_tabla("rnc_productos")
  names(ediciones)[names(ediciones) == "edicion"] <- "year"
  ediciones <- ediciones[registro_se_lee("sig_rnc", ediciones$year), ]
  ediciones <- ediciones[order(ediciones$year), ]
  rownames(ediciones) <- NULL
  ediciones
}

# Fila de la edicion que corresponde a `year`.
rnc_edicion <- function(year) {
  ediciones <- rnc_ediciones()
  numero <- validar_year(year, ediciones$year, "sig_rnc")
  ediciones[ediciones$year == numero, ]
}

# Capas de una edicion, en el orden del vocabulario, con el tamaño de su
# descarga. Una capa que no este en el vocabulario no se ofrece.
rnc_capas_edicion <- function(year) {
  capas <- registro_tabla("rnc_capas")
  capas <- capas[capas$year == year & capas$capa %in% rnc_vocabulario()$capa, ]
  capas <- capas[order(match(capas$capa, rnc_vocabulario()$capa)), ]
  rownames(capas) <- NULL
  capas
}

# Lista de las capas de una edicion para los mensajes, con el tamaño de la
# descarga de cada una cuando se conoce: "red_vial" (591 MB), "union" (54 MB).
rnc_lista_capas <- function(year) {
  capas <- rnc_capas_edicion(year)
  tamanos <- vapply(capas$bytes, function(bytes) {
    if (is.na(bytes)) "" else paste0(" (", tamano_texto(bytes), ")")
  }, character(1))
  paste0("\"", capas$capa, "\"", tamanos, collapse = ", ")
}

# Valida `capa` y la devuelve con el nombre del vocabulario.
rnc_capa <- function(capa, edicion) {
  year <- edicion$year
  if (missing(capa) || is.null(capa)) {
    detener("Debes indicar la capa en `capa`. Capas de la edici\u00f3n ", year, ": ", rnc_lista_capas(year), ".")
  }
  validar_escalar(capa, "capa")
  if (!is.character(capa)) {
    detener("`capa` debe ser el nombre de una capa, entre comillas (por ejemplo, \"puente\").")
  }
  pedida <- capa
  buscada <- rnc_normalizar(pedida)
  if (buscada == "unionp") {
    detener(
      "`capa = ", comillas(pedida), "` es el nombre que el INEGI le da a la capa de uniones desde 2025. ",
      "En sig_rnc() esa capa se llama \"union\" en todas las ediciones: usa capa = \"union\"."
    )
  }
  vocabulario <- rnc_vocabulario()$capa
  capa <- vocabulario[match(buscada, rnc_normalizar(vocabulario))]
  if (is.na(capa)) {
    detener(
      "`capa = ", comillas(pedida), "` no es una opci\u00f3n v\u00e1lida. Capas de la edici\u00f3n ", year, ": ",
      rnc_lista_capas(year), "."
    )
  }
  if (!capa %in% rnc_capas_edicion(year)$capa) {
    todas <- registro_tabla("rnc_capas")
    desde <- suppressWarnings(min(todas$year[todas$capa == capa]))
    detener(
      "La edici\u00f3n ", year, " de la Red Nacional de Caminos no tiene la capa ", comillas(capa),
      if (is.finite(desde) && desde > year) paste0(", que existe desde ", desde),
      ". Capas de esa edici\u00f3n: ", rnc_lista_capas(year),
      ". bases_importinegi(\"sig_rnc\") lista las capas de todas las ediciones."
    )
  }
  capa
}

# Descarga -----------------------------------------------------------------------------

# Carpeta donde se guardan las descargas de la Red Nacional de Caminos: la
# copia local del usuario si la activo (opcion importinegi.cache) o, si no, una
# carpeta temporal que dura la sesion de R. Asi, pedir otra vez una capa, u
# otra capa del mismo GeoPackage, no repite la descarga.
rnc_ruta_local <- function(nombre) {
  carpeta <- if (isTRUE(getOption("importinegi.cache", FALSE))) {
    file.path(inegi_cache_dir(), "rnc")
  } else {
    file.path(tempdir(), "importinegi", "rnc")
  }
  file.path(carpeta, nombre)
}

# Archivos de una capa en el indice de un zip: sus filas, con la extension de
# cada una, o NULL si la capa no esta. De un mapa interesan los archivos que
# lee GDAL; de una tabla, el DBF. Los nombres se comparan sin distinguir
# mayusculas: en 2014, "Red_Vial.shp" viene con "red_vial.dbf".
rnc_archivos_capa <- function(indice, capa) {
  vocabulario <- rnc_vocabulario()
  extensiones <- if (vocabulario$tabla[vocabulario$capa == capa]) c("dbf", "cpg") else c("shp", "shx", "dbf", "prj", "cpg")
  nombres <- tolower(indice$nombre)
  extension <- tools::file_ext(nombres)
  filas <- which(tools::file_path_sans_ext(basename(nombres)) == capa & extension %in% extensiones)
  if (length(filas) == 0) {
    return(NULL)
  }
  # Si la capa estuviera en varias carpetas, la menos anidada
  profundidad <- lengths(strsplit(nombres[filas], "/", fixed = TRUE))
  filas <- filas[profundidad == min(profundidad)]
  partes <- indice[filas, ]
  partes$extension <- extension[filas]
  rownames(partes) <- NULL
  partes
}

# Ubica los archivos de una capa en el producto de una edicion: en su zip o,
# si no estan ahi, en uno de los zip que el producto guarda sin comprimir (2016
# y 2022). Con exigir = FALSE devuelve NULL si la capa no esta.
rnc_ubicar <- function(fuente, capa, exigir = TRUE) {
  indice <- zip_fuente_indice(fuente)
  partes <- rnc_archivos_capa(indice, capa)
  if (is.null(partes)) {
    internos <- indice[grepl("[.]zip$", indice$nombre, ignore.case = TRUE) & indice$metodo == 0, ]
    internos <- internos[order(-internos$comprimido), ]
    for (i in seq_len(nrow(internos))) {
      interno <- zip_fuente_indice(fuente, zip_fuente_datos(fuente, internos[i, ]), internos$comprimido[i])
      partes <- rnc_archivos_capa(interno, capa)
      if (!is.null(partes)) {
        break
      }
    }
  }
  tabla <- rnc_vocabulario()$tabla[rnc_vocabulario()$capa == capa]
  necesarias <- if (tabla) "dbf" else c("shp", "shx", "dbf")
  completa <- !is.null(partes) && !anyDuplicated(partes$extension) && all(necesarias %in% partes$extension)
  if (completa) {
    return(partes)
  }
  if (!exigir && is.null(partes)) {
    return(NULL)
  }
  detener(
    "El archivo ", fuente$nombre, " no tiene la estructura esperada: ",
    if (is.null(partes)) "no contiene la capa " else "no contiene completa la capa ", comillas(capa),
    ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
  )
}

# Zip local con los archivos de una capa de una edicion en shapefile, con el
# nombre de la capa ("puente.shp", "puente.dbf"...). Si no se tiene, se arma
# con los archivos de la capa, que se descargan del producto del INEGI sin
# descargar el producto.
#
# Si el servidor no atiende las solicitudes parciales, envia el producto
# completo: se conserva, y las capas se toman de el.
rnc_paquete <- function(edicion, capa) {
  year <- edicion$year
  destino <- rnc_ruta_local(paste0("rnc_", year, "_", capa, ".zip"))
  if (file.exists(destino) && zip_completo(destino)) {
    message("Usando la copia local de la capa ", comillas(capa), " de ", year, ".")
    return(destino)
  }
  url <- inegi_url(edicion$ruta)
  completo <- rnc_ruta_local(basename(url))
  if (file.exists(completo) && zip_completo(completo)) {
    message("Usando la copia local de ", basename(url), ".")
    fuente <- zip_fuente_local(completo)
  } else {
    registro <- rnc_capas_edicion(year)
    registro <- registro[registro$capa == capa, ]
    if (isTRUE(registro$bytes > rnc_limite_aviso())) {
      message(
        "La capa ", comillas(capa), " de ", year, " pesa ", tamano_texto(registro$bytes), " (",
        tamano_texto(registro$bytes_sin_comprimir), " sin comprimir): la descarga y la lectura pueden tardar ",
        "varios minutos."
      )
    }
    fuente <- zip_fuente_remota(url, completo, tamano_texto(edicion$bytes))
    if (isTRUE(fuente$completa) && !isTRUE(fuente$avisado)) {
      message(
        "El servidor del INEGI no permiti\u00f3 descargar solo la capa: se descarg\u00f3 el archivo completo de la ",
        "edici\u00f3n ", year, " (", tamano_texto(fuente$tamano), "), que se conserva durante la sesi\u00f3n de R."
      )
    }
  }
  partes <- rnc_ubicar(fuente, capa)
  if (identical(fuente$tipo, "remota")) {
    message(
      "Descargando la capa ", comillas(capa), " de la Red Nacional de Caminos ", year, " (",
      tamano_texto(sum(partes$comprimido)), "; es una parte de ", fuente$nombre, ") ..."
    )
  }
  zip_fuente_empacar(fuente, partes, paste0(capa, ".", partes$extension), destino, progreso = TRUE)
  destino
}

# GeoPackage local de una edicion. Todas las capas estan en un solo archivo
# comprimido dentro del producto: se descarga el producto completo, se extrae
# el GeoPackage y se conserva solo este.
rnc_gpkg <- function(edicion) {
  year <- edicion$year
  destino <- rnc_ruta_local(paste0("rnc_", year, ".gpkg"))
  if (file.exists(destino)) {
    message("Usando la copia local del GeoPackage de ", year, ".")
    return(destino)
  }
  url <- inegi_url(edicion$ruta)
  message(
    "En ", year, ", el INEGI publica todas las capas de la Red Nacional de Caminos en un solo archivo ",
    "GeoPackage: se descarga completo (", tamano_texto(edicion$bytes), ") y se conserva durante la sesi\u00f3n de R, ",
    "para no repetir la descarga con otras capas."
  )
  zip <- inegi_descargar(
    url, destino = rnc_ruta_local(basename(url)), tamano = tamano_texto(edicion$bytes), cache = FALSE
  )
  on.exit(unlink(zip), add = TRUE)
  fuente <- zip_fuente_local(zip)
  indice <- zip_fuente_indice(fuente)
  gpkg <- indice[grepl("[.]gpkg$", indice$nombre, ignore.case = TRUE), ]
  if (nrow(gpkg) != 1) {
    detener(
      "El archivo ", basename(zip), " no tiene la estructura esperada: ",
      if (nrow(gpkg) == 0) "no contiene un archivo GeoPackage" else "contiene varios archivos GeoPackage",
      ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  message("Descomprimiendo ", basename(gpkg$nombre), " (", tamano_texto(gpkg$tamano), ") ...")
  carpeta <- tempfile("importinegi_", tmpdir = dirname(destino))
  dir.create(carpeta, recursive = TRUE)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  # El archivo se extrae con un nombre propio, sin usar el que trae el zip
  paquete <- file.path(carpeta, "gpkg.zip")
  zip_fuente_empacar(fuente, gpkg, "rnc.gpkg", paquete)
  unlink(zip)
  zip_extraer_completo(paquete, carpeta)
  unlink(paquete)
  extraido <- file.path(carpeta, "rnc.gpkg")
  if (!file.rename(extraido, destino)) {
    file.copy(extraido, destino, overwrite = TRUE)
  }
  destino
}

# Lectura -----------------------------------------------------------------------------

# Lee una capa de una edicion en shapefile. Los mapas se leen con sf, que toma
# la codificacion que declara cada capa. Las tablas se leen con leer_dbf(): la
# de tarifas esta en UTF-8 en todas las ediciones, pero de 2014 a 2021 su DBF
# declara una pagina de codigos de Windows y GDAL la recodificaria ("TorreÃ³n"
# en lugar de "Torreón"); leer_dbf() deja como esta el texto que ya es UTF-8.
rnc_leer_shp <- function(edicion, capa, tabla) {
  paquete <- rnc_paquete(edicion, capa)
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
  if (tabla) {
    leer_dbf(file.path(carpeta, paste0(capa, ".dbf")))
  } else {
    # Las marcas se convierten despues, en rnc_obtener(), en todos los formatos
    marcogeo_leer(file.path(carpeta, paste0(capa, ".shp")), marcas = "NULL")
  }
}

# Lee una capa del GeoPackage de una edicion. Las tablas sin geometria se leen
# igual: sf las devuelve como data.frame, con una advertencia que aqui no
# aplica, y sin marcar su texto como UTF-8, que es la codificacion de todo
# GeoPackage.
rnc_leer_gpkg <- function(edicion, capa) {
  gpkg <- rnc_gpkg(edicion)
  disponibles <- sf::st_layers(gpkg)$name
  nombre <- disponibles[match(rnc_nombres_inegi(capa), tolower(disponibles))]
  nombre <- nombre[!is.na(nombre)][1]
  if (is.na(nombre)) {
    detener(
      "El archivo GeoPackage de ", edicion$year, " no tiene la estructura esperada: no contiene la capa ",
      comillas(capa), ". Contiene: ", enumerar(disponibles),
      ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  datos <- withCallingHandlers(
    sf::st_read(gpkg, layer = nombre, quiet = TRUE, stringsAsFactors = FALSE),
    warning = function(w) {
      if (grepl("no simple feature geometries present", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  if (!inherits(datos, "sf")) {
    texto <- vapply(datos, is.character, logical(1))
    datos[texto] <- lapply(datos[texto], marcar_utf8)
  }
  nulos_a_na(datos)
}

# Motor de sig_rnc(). Devuelve siempre una sola capa: un objeto de clase sf en
# las capas con geometria, con esa columna llamada GEOMETRY (ver
# nombrar_geometria()), y un data.frame en las tablas sin ella. Al terminar
# describe en un mensaje las coordenadas de la capa (ver utils-crs.R).
rnc_obtener <- function(year, capa) {
  edicion <- rnc_edicion(year)
  capa <- rnc_capa(capa, edicion)
  requiere_paquete("sf")
  tabla <- rnc_vocabulario()$tabla[rnc_vocabulario()$capa == capa]
  datos <- if (edicion$formato == "gpkg") rnc_leer_gpkg(edicion, capa) else rnc_leer_shp(edicion, capa, tabla)
  datos <- nulos_a_na(datos, marcas = rnc_marcas())
  attr(datos, "fuente") <- inegi_url(edicion$ruta)
  if (inherits(datos, "sf")) {
    message(crs_mensaje(datos) %||% paste0(
      "El archivo del INEGI no declara las coordenadas de esta capa: se devuelve sin esa declaraci\u00f3n. ",
      "La secci\u00f3n \"Proyeccion cartografica\" de ?sig_rnc indica las que usa la Red Nacional de Caminos."
    ))
  }
  nombrar_geometria(datos)
}

# Consulta -----------------------------------------------------------------------------

# Ediciones de la Red Nacional de Caminos para bases_importinegi(): una fila por
# edicion, con sus capas en `tablas`.
rnc_bases <- function() {
  ediciones <- rnc_ediciones()
  filas <- lapply(seq_len(nrow(ediciones)), function(i) {
    edicion <- ediciones[i, ]
    data.frame(
      proyecto = "sig_rnc",
      year = edicion$year,
      modulo = NA_character_,
      base = "rnc",
      descripcion = edicion$titulo,
      tablas = paste(rnc_capas_edicion(edicion$year)$capa, collapse = ", "),
      cobertura = "nacional",
      formato = edicion$formato,
      tamano_mb = round(edicion$bytes / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
