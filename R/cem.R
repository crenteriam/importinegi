# Continuo de Elevaciones Mexicano (CEM): versiones, descarga y lectura ------------
#
# El CEM es un raster: una cuadricula con la altitud de cada celda, en metros
# enteros. El INEGI publica dos versiones, que no son comparables entre si: la 3.0
# (2013), a 15, 30, 60, 90 y 120 metros, y la 4.0 (2025), solo a 15.
#
# Las versiones estan en la tabla `cem_productos` del registro, y la direccion y el
# tamaño de cada archivo, en `cem_archivos`.
#
# La funcion devuelve un objeto SpatRaster de terra que lee el archivo del disco: por
# eso el archivo extraido se conserva en la carpeta temporal mientras dura la sesion.

# Versiones ------------------------------------------------------------------------

# Tabla `cem_productos`: una fila por version y resolucion. `year` es el año en que el
# INEGI publico la version; `franja`, lo que cada archivo trae alrededor de la entidad,
# escrito como se dice en el mensaje; `sin_islas`, las claves de las entidades a las que
# les faltan islas, y `oeste` y `norte`, un punto de la cuadricula en que se unen las
# entidades, solo si no comparten la misma.
cem_productos <- function() {
  productos <- registro_tabla("cem_productos")
  productos <- productos[registro_se_lee("sig_cem", productos$year, productos$resolucion), , drop = FALSE]
  productos <- productos[order(productos$year, productos$resolucion), ]
  rownames(productos) <- NULL
  productos
}

# Una fila por version, de la mas antigua a la mas reciente.
cem_ediciones <- function() {
  ediciones <- cem_productos()[c("year", "version", "titulo")]
  ediciones <- ediciones[!duplicated(ediciones$year), ]
  rownames(ediciones) <- NULL
  ediciones
}

# "La version 3.0 se usa a partir de 2013 y la 4.0, a partir de 2025."
cem_vigencias <- function(ediciones = cem_ediciones()) {
  n <- nrow(ediciones)
  partes <- paste0("la ", ediciones$version, ", a partir de ", ediciones$year)
  partes[1] <- paste0("La versi\u00f3n ", ediciones$version[1], " se usa a partir de ", ediciones$year[1])
  texto <- if (n > 2) {
    paste0(paste(partes[-n], collapse = "; "), ", y ", partes[n])
  } else {
    paste(partes, collapse = " y ")
  }
  paste0(" ", texto, ".")
}

# Nota del error de `year` cuando el año no es el de una version: dice cual le
# corresponde y como se pide.
cem_nota_year <- function(numero) {
  ediciones <- cem_ediciones()
  ultima <- ediciones[nrow(ediciones), ]
  if (numero < ediciones$year[1]) {
    return(paste0("El INEGI ya no publica las versiones anteriores a la ", ediciones$version[1], ". "))
  }
  if (numero > ultima$year) {
    return(paste0(
      "La versi\u00f3n m\u00e1s reciente es la ", ultima$version, ", que se pide con `year = ", ultima$year, "`. "
    ))
  }
  vigente <- ediciones[max(which(ediciones$year < numero)), ]
  paste0(
    "En ", numero, ", la versi\u00f3n vigente era la ", vigente$version, ", que se pide con `year = ", vigente$year,
    "`. "
  )
}

# Fila de la version que corresponde a `year`. Si se escribe el numero de la version
# (4, "4.0", "version 4"), el error dice con que año se pide.
cem_edicion <- function(year) {
  ediciones <- cem_ediciones()
  cierre <- cem_vigencias(ediciones)
  if (length(year) == 1 && !is.na(year) && (is.numeric(year) || is.character(year))) {
    escrita <- sub("^(cem|version|v)[ .]*", "", tolower(trimws(chartr("\u00f3\u00d3", "oO", as.character(year)))))
    if (grepl("^[0-9]([.][0-9])?$", escrita)) {
      cual <- match(as.numeric(escrita), as.numeric(ediciones$version))
      if (!is.na(cual)) {
        detener(
          "`year = ", comillas(year), "` no es un a\u00f1o. La versi\u00f3n ", ediciones$version[cual],
          " se pide con `year = ", ediciones$year[cual], "`. A\u00f1os disponibles en sig_cem(): ",
          enumerar(ediciones$year), ".", cierre
        )
      }
    }
  }
  numero <- validar_year(year, ediciones$year, "sig_cem", nota = cem_nota_year, cierre = cierre)
  ediciones[ediciones$year == numero, ]
}

# Resolucion -------------------------------------------------------------------------

# "30, 60, 90 y 120"
cem_lista <- function(valores) {
  n <- length(valores)
  if (n > 1) paste(paste(valores[-n], collapse = ", "), "y", valores[n]) else as.character(valores)
}

cem_resoluciones <- function(year) {
  productos <- cem_productos()
  productos$resolucion[productos$year == year]
}

# Valida `resolucion` y devuelve la fila de `cem_productos` que le corresponde. Acepta
# el numero de metros, tambien escrito como texto ("120", "120 m").
cem_resolucion <- function(resolucion, edicion) {
  propias <- cem_resoluciones(edicion$year)
  validar_escalar(resolucion, "resolucion")
  texto <- sub(" *(m|metros?)$", "", trimws(tolower(as.character(resolucion))))
  numero <- if (grepl("^[0-9]+$", texto)) as.integer(texto) else NA_integer_
  if (numero %in% propias) {
    productos <- cem_productos()
    return(productos[productos$year == edicion$year & productos$resolucion == numero, ])
  }
  if (!is.na(numero)) {
    registro_exigir_version("sig_cem", edicion$year, numero)
  }
  ediciones <- cem_ediciones()
  otras <- ediciones[vapply(ediciones$year, function(year) numero %in% cem_resoluciones(year), logical(1)), ]
  if (nrow(otras) > 0) {
    detener(
      "`resolucion = ", comillas(resolucion), "` no est\u00e1 disponible en la versi\u00f3n ", edicion$version,
      ", que el INEGI publica solo a ", cem_lista(propias), " metros. A ", numero, " metros est\u00e1 la versi\u00f3n ",
      otras$version[nrow(otras)], ": usa `year = ", otras$year[nrow(otras)], "`.",
      if (numero > max(propias)) " Para reducir el detalle de una capa ya descargada, usa terra::aggregate()."
    )
  }
  detener(
    "`resolucion = ", comillas(resolucion), "` no es una opci\u00f3n v\u00e1lida. Resoluciones de la versi\u00f3n ",
    edicion$version, ", en metros: ", enumerar(propias), "."
  )
}

# Entidades --------------------------------------------------------------------------

# Archivos de una version y una resolucion (`producto` es su fila de `cem_productos`): uno
# por entidad ("01" a "32") y, si la funcion lo ofrece, el de todo el pais ("00"), que puede
# venir en varias partes. Con `claves`, solo los de esas entidades.
cem_archivos <- function(producto, claves = NULL) {
  archivos <- registro_tabla("cem_archivos")
  archivos <- archivos[archivos$year == producto$year & archivos$resolucion == producto$resolucion, ]
  archivos <- archivos[archivos$entidad %in% inegi_estados()$clave, ]
  if (!is.null(claves)) {
    faltan <- setdiff(claves, archivos$entidad)
    if (length(faltan) > 0) {
      detener(
        "El registro de bases de datos no tiene el archivo de ", marcogeo_lista_entidades(faltan),
        " de la versi\u00f3n ", producto$version, " del Continuo de Elevaciones Mexicano, a ", producto$resolucion,
        " metros."
      )
    }
    archivos <- archivos[archivos$entidad %in% claves, ]
  }
  archivos <- archivos[order(archivos$entidad, archivos$parte), ]
  rownames(archivos) <- NULL
  archivos
}

# Lo que se descarga de cada archivo: la capa o, si el INEGI lo publica en partes, todo.
cem_bytes <- function(archivos) {
  ifelse(is.na(archivos$bytes_capa), archivos$bytes, archivos$bytes_capa)
}

# La capa de todo el pais que menos pesa, para sugerirla cuando se pide una muy grande:
# "La version 3.0 a 120 metros pesa 160 MB: sig_cem(2013, estado = "nacional", ...)."
cem_mas_ligera <- function() {
  archivos <- registro_tabla("cem_archivos")
  archivos <- archivos[archivos$entidad == "00", ]
  archivos <- archivos[which.max(archivos$resolucion), ]
  ediciones <- cem_ediciones()
  paste0(
    " La versi\u00f3n ", ediciones$version[ediciones$year == archivos$year], " a ", archivos$resolucion,
    " metros pesa ", tamano_texto(cem_bytes(archivos)), ": sig_cem(", archivos$year,
    ", estado = \"nacional\", resolucion = ", archivos$resolucion, ")."
  )
}

# Claves de las entidades pedidas. Sin `estado`, Aguascalientes, con un aviso (E-4). Si
# el INEGI no publica un archivo de todo el pais que R pueda abrir, "nacional" son las 32
# entidades unidas (E-2).
cem_claves <- function(estado, producto) {
  archivos <- cem_archivos(producto)
  hay_nacional <- "00" %in% archivos$entidad
  todo <- tamano_texto(cem_bytes(if (hay_nacional) archivos[archivos$entidad == "00", ] else archivos))
  if (is.null(estado)) {
    message(
      "No indicaste `estado`: se descarga la capa de Aguascalientes. Para todo el pa\u00eds usa ",
      "estado = \"nacional\" (", todo, ").", if (!hay_nacional) cem_mas_ligera()
    )
    return("01")
  }
  # Las claves de las entidades llegan a 32: 60, 90 y 120 solo pueden ser resoluciones
  numero <- if (length(estado) == 1) suppressWarnings(as.numeric(as.character(estado))) else NA
  if (!is.na(numero) && numero > 32 && numero %in% registro_tabla("cem_archivos")$resolucion) {
    detener(
      "`estado = ", comillas(estado), "` no es una entidad. Si es la resoluci\u00f3n, va en `resolucion`: sig_cem(",
      producto$year, ", resolucion = ", estado, ")."
    )
  }
  claves <- sort(estados_claves(estado))
  if ("00" %in% claves && !hay_nacional) {
    message(
      "La capa de todo el pa\u00eds a ", producto$resolucion, " metros se arma con las de las 32 entidades (", todo,
      ").", cem_mas_ligera()
    )
    return(sort(unique(archivos$entidad)))
  }
  claves
}

# Descarga ----------------------------------------------------------------------------

# Carpeta de las capas ya extraidas, que terra lee mientras dura la sesion.
cem_carpeta <- function() {
  file.path(tempdir(), "importinegi", "cem")
}

# Zip con la capa: en la copia local del usuario, si la activo, o en la carpeta temporal.
cem_zip <- function(archivo) {
  carpeta <- if (inegi_cache()) file.path(inegi_cache_dir(), "cem") else cem_carpeta()
  file.path(carpeta, paste0("cem_", archivo$year, "_", archivo$resolucion, "_", archivo$entidad, ".zip"))
}

# Archivo de la capa ya extraida, o NA si todavia no se ha extraido.
cem_extraida <- function(archivo) {
  base <- file.path(cem_carpeta(), paste0("cem_", archivo$year, "_", archivo$resolucion, "_", archivo$entidad))
  rutas <- paste0(base, c(".tif", ".bil"))
  rutas[file.exists(rutas)][1]
}

# Filas del indice de un zip con los archivos de la capa. Se buscan por su extension:
# el nombre cambia de una entidad a otra, y siete de la version 4.0 traen acentos que
# no son UTF-8.
cem_partes <- function(indice) {
  extension <- tolower(sub("^.*[.]", "", indice$nombre))
  tif <- which(extension == "tif")
  bil <- match(c("bil", "hdr", "prj"), extension)
  if (length(tif) == 1) {
    return(cbind(indice[tif, ], extension = "tif"))
  }
  if (length(tif) == 0 && !anyNA(bil) && sum(extension == "bil") == 1) {
    return(cbind(indice[bil, ], extension = c("bil", "hdr", "prj")))
  }
  NULL
}

# Descarga las partes en que el INEGI publica un archivo de todo el pais y las une en un
# solo zip. Una parte suelta no tiene el final de un zip: solo ya unidas se puede saber si
# llegaron completas.
cem_unir_partes <- function(archivos) {
  destino <- file.path(cem_carpeta(), nombre_url(sub("[.][0-9]{3}$", "", archivos$ruta[1])))
  unlink(destino)
  for (i in seq_len(nrow(archivos))) {
    parte <- inegi_descargar(
      archivos$ruta[i], destino = paste0(destino, ".parte"), tamano = tamano_texto(archivos$bytes[i]), cache = FALSE
    )
    unida <- file.append(destino, parte)
    unlink(parte)
    if (!unida) {
      break
    }
  }
  if (!zip_completo(destino)) {
    unlink(destino)
    detener("La descarga de ", basename(destino), " qued\u00f3 incompleta. Intenta de nuevo.")
  }
  destino
}

# Descarga la capa de una entidad, o la de todo el pais, y devuelve la ruta del raster
# extraido. Del zip se descargan solo los archivos de la capa (D-6): el resto son
# versiones reducidas para otros programas.
cem_raster <- function(archivos) {
  archivo <- archivos[1, ]
  extraida <- cem_extraida(archivo)
  if (!is.na(extraida)) {
    return(extraida)
  }
  zip <- cem_zip(archivo)
  if (!file.exists(zip) || !zip_completo(zip)) {
    # Antes de descargar: si no, el error llegaria despues, y en ingles
    dir.create(dirname(zip), recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(dirname(zip))) {
      detener(
        "No se pudo crear la carpeta ", dirname(zip), ", donde se guardar\u00eda la descarga.",
        if (inegi_cache()) " Revisa la opci\u00f3n `importinegi.cache_dir`."
      )
    }
    completo <- file.path(cem_carpeta(), nombre_url(archivo$ruta))
    fuente <- if (nrow(archivos) > 1) {
      zip_fuente_local(cem_unir_partes(archivos))
    } else if (file.exists(completo) && zip_completo(completo)) {
      zip_fuente_local(completo)
    } else {
      zip_fuente_remota(inegi_url(archivo$ruta), completo, tamano_texto(archivo$bytes))
    }
    partes <- cem_partes(zip_fuente_indice(fuente))
    if (is.null(partes)) {
      detener(
        "El archivo ", fuente$nombre, " no tiene la estructura esperada: no contiene un r\u00e1ster en TIFF o en ",
        "BIL. Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
      )
    }
    zip_fuente_empacar(fuente, partes, paste0("cem.", partes$extension), zip, progreso = TRUE)
    if (nrow(archivos) > 1) {
      unlink(fuente$ruta)
    }
  }
  temporal <- tempfile("importinegi_", tmpdir = cem_carpeta())
  dir.create(temporal, recursive = TRUE)
  on.exit(unlink(temporal, recursive = TRUE), add = TRUE)
  extraido <- tryCatch(zip_extraer_completo(zip, temporal), error = function(e) e)
  if (inherits(extraido, "error") || !inegi_cache()) {
    unlink(zip)
  }
  if (inherits(extraido, "error")) {
    detener(
      "La capa de ", dcah_lugares(archivo$entidad), " lleg\u00f3 incompleta o da\u00f1ada (",
      sub("[.]$", "", conditionMessage(extraido)), "). Intenta de nuevo."
    )
  }
  archivos_capa <- list.files(temporal)
  destinos <- file.path(
    cem_carpeta(),
    paste0("cem_", archivo$year, "_", archivo$resolucion, "_", archivo$entidad, sub("^cem", "", archivos_capa))
  )
  # El .bil o el .tif al final: si esta, la capa esta completa
  orden <- order(grepl("[.](bil|tif)$", destinos))
  file.rename(file.path(temporal, archivos_capa)[orden], destinos[orden])
  cem_extraida(archivo)
}

cem_avisar_descarga <- function(producto, archivos) {
  por_entidad <- split(archivos, archivos$entidad)
  guardadas <- vapply(por_entidad, function(a) {
    !is.na(cem_extraida(a[1, ])) || (file.exists(cem_zip(a[1, ])) && zip_completo(cem_zip(a[1, ])))
  }, logical(1))
  que <- paste0("Continuo de Elevaciones Mexicano ", producto$version, ", a ", producto$resolucion, " metros: ")
  if (any(guardadas)) {
    message("Usando la copia local del ", que, dcah_lugares(names(por_entidad)[guardadas]), ".")
  }
  if (!all(guardadas)) {
    nuevas <- archivos[archivos$entidad %in% names(por_entidad)[!guardadas], ]
    message(
      "Descargando el ", que, dcah_lugares(unique(nuevas$entidad)), " (", tamano_texto(cem_bytes(nuevas)), ") ..."
    )
  }
  invisible(NULL)
}

# Lectura -------------------------------------------------------------------------------

# Une varias entidades en un raster virtual: un archivo pequeño que dice donde va cada
# una, sin copiar los datos.
#
# En la version 4.0 todas las entidades comparten la cuadricula. En la 3.0, cada una tiene
# la suya. El registro guarda, por resolucion, un punto de la cuadricula de la que salieron
# (`oeste` y `norte`): cada entidad se lleva a ella, a menos de media celda, sin cambiar
# ninguna altitud. Asi quedan en el lugar que tienen en el archivo de todo el pais. Entre
# dos vecinas pueden faltar celdas, que el INEGI dejo fuera de las dos al recortarlas. Si
# una version no tiene esa referencia y sus entidades no coinciden, no se unen: habria que
# calcular altitudes nuevas.
#
# El atributo `movida` es el mayor corrimiento, en celdas.
cem_unir <- function(rutas, producto) {
  capas <- lapply(rutas, terra::rast)
  celda <- terra::res(capas[[1]])
  orillas <- vapply(capas, function(capa) as.vector(terra::ext(capa))[c("xmin", "ymax")], numeric(2))
  con_referencia <- !is.na(producto$oeste)
  origen <- if (con_referencia) c(producto$oeste, producto$norte) else orillas[, 1]
  lugar <- rbind((orillas[1, ] - origen[1]) / celda[1], (origen[2] - orillas[2, ]) / celda[2])
  movida <- max(abs(lugar - round(lugar)))
  iguales <- vapply(capas, function(capa) max(abs(terra::res(capa) / celda - 1)) < 1e-6, logical(1))
  bandas <- lapply(rutas, cem_banda)
  tipos <- unique(vapply(bandas, function(banda) banda$tipo, character(1)))
  if (!all(iguales) || length(tipos) > 1 || (!con_referencia && movida > cem_tolerancia())) {
    detener(
      "Las capas de estas entidades no comparten la misma cuadr\u00edcula y no se pueden unir sin cambiar las ",
      "altitudes. Desc\u00e1rgalas por separado, una en cada llamada."
    )
  }
  anchos <- vapply(capas, terra::ncol, numeric(1))
  altos <- vapply(capas, terra::nrow, numeric(1))
  columna <- round(lugar[1, ])
  renglon <- round(lugar[2, ])
  x <- columna - min(columna)
  y <- renglon - min(renglon)
  sin_dato <- vapply(bandas, function(banda) banda$sin_dato, numeric(1))
  entero <- function(valor) sprintf("%.0f", valor)
  decimal <- function(valor) formatC(valor, digits = 15, format = "g")
  destino <- tempfile("union_", tmpdir = cem_carpeta(), fileext = ".vrt")
  lineas <- c(
    paste0("<VRTDataset rasterXSize=\"", entero(max(x + anchos)), "\" rasterYSize=\"", entero(max(y + altos)), "\">"),
    paste0("<SRS>", cem_escapar(terra::crs(capas[[1]])), "</SRS>"),
    paste0(
      "<GeoTransform>", decimal(origen[1] + min(columna) * celda[1]), ", ", decimal(celda[1]), ", 0, ",
      decimal(origen[2] - min(renglon) * celda[2]), ", 0, ", decimal(-celda[2]), "</GeoTransform>"
    ),
    paste0("<VRTRasterBand dataType=\"", tipos, "\" band=\"1\">"),
    paste0("<NoDataValue>", entero(sin_dato[1]), "</NoDataValue>"),
    paste0(
      "<ComplexSource><SourceFilename relativeToVRT=\"1\">", basename(rutas), "</SourceFilename>",
      "<SourceBand>1</SourceBand>",
      "<SrcRect xOff=\"0\" yOff=\"0\" xSize=\"", entero(anchos), "\" ySize=\"", entero(altos), "\"/>",
      "<DstRect xOff=\"", entero(x), "\" yOff=\"", entero(y), "\" xSize=\"", entero(anchos), "\" ySize=\"",
      entero(altos), "\"/><NODATA>", entero(sin_dato), "</NODATA></ComplexSource>"
    ),
    "</VRTRasterBand>", "</VRTDataset>"
  )
  writeLines(lineas, destino)
  capa <- terra::rast(destino)
  attr(capa, "movida") <- movida
  capa
}

# Corrimiento, en celdas, que se debe solo al redondeo de las coordenadas.
cem_tolerancia <- function() {
  0.01
}

cem_escapar <- function(texto) {
  for (cambio in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c("\"", "&quot;"))) {
    texto <- gsub(cambio[1], cambio[2], texto, fixed = TRUE)
  }
  texto
}

# Tipo de los valores de un archivo ("Int16", enteros de dos bytes, en las dos versiones) y
# el valor con que marca las celdas sin dato (-32768 o 32767), segun la descripcion de GDAL.
cem_banda <- function(ruta) {
  descripcion <- terra::describe(ruta)
  leer <- function(patron, omision) {
    hallado <- regmatches(descripcion, regexpr(patron, descripcion, perl = TRUE))
    if (length(hallado) == 0) omision else hallado[1]
  }
  list(
    tipo = leer("(?<= Type=)[A-Za-z0-9]+", "Int16"),
    sin_dato = as.numeric(leer("(?<=NoData Value=)[-+.0-9eE]+", "-32768"))
  )
}

# Mensaje de las coordenadas, con las palabras de las demas capas, sin necesitar sf.
# NULL si el archivo no declara nada.
cem_mensaje_crs <- function(capa) {
  wkt <- terra::crs(capa)
  if (is.na(wkt) || !nzchar(wkt)) {
    return(NULL)
  }
  declarado <- terra::crs(capa, describe = TRUE)
  crs_texto(crs_describir(list(
    wkt = wkt, proj4string = terra::crs(capa, proj = TRUE), geografica = terra::is.lonlat(capa),
    Name = declarado$name, epsg = suppressWarnings(as.integer(declarado$code %||% NA))
  )))
}

# Motor de sig_cem().
cem_obtener <- function(year, estado = NULL, resolucion = 15) {
  edicion <- cem_edicion(year)
  producto <- cem_resolucion(resolucion, edicion)
  claves <- cem_claves(estado, producto)
  archivos <- cem_archivos(producto, claves)
  requiere_paquete("terra")
  cem_avisar_descarga(producto, archivos)
  rutas <- vapply(split(archivos, archivos$entidad), cem_raster, character(1))
  capa <- if (length(rutas) > 1) cem_unir(rutas, producto) else terra::rast(rutas)
  movida <- attr(capa, "movida")
  attr(capa, "movida") <- NULL
  names(capa) <- "ALTITUD"
  attr(capa, "fuente") <- inegi_url(archivos$ruta)
  if (!is.na(producto$franja) && nzchar(producto$franja)) {
    message(
      "El archivo de cada entidad incluye una franja a su alrededor, de ", producto$franja, ". Antes de calcular ",
      "estad\u00edsticas de la entidad, recorta la capa con su l\u00edmite: ver ?sig_cem."
    )
  }
  if (any(claves %in% strsplit(producto$sin_islas, " ", fixed = TRUE)[[1]])) {
    message(
      "La versi\u00f3n ", producto$version, " no trae datos de las islas, salvo algunas pegadas a la costa: faltan, ",
      "por ejemplo, Cozumel, Cedros y Tibur\u00f3n."
    )
  }
  if (!is.null(movida) && movida > cem_tolerancia()) {
    message(
      "Cada entidad tiene su propia cuadr\u00edcula: para unirlas, cada una se movi\u00f3 menos de media celda (",
      producto$resolucion / 2, " metros). Ninguna altitud cambi\u00f3. En el l\u00edmite entre dos entidades pueden ",
      "quedar celdas sin dato."
    )
  }
  coordenadas <- cem_mensaje_crs(capa)
  if (!is.null(coordenadas)) {
    message(coordenadas)
  }
  capa
}

# Consulta -------------------------------------------------------------------------------

# Filas de bases_importinegi(): una por version y resolucion.
cem_bases <- function() {
  productos <- cem_productos()
  filas <- lapply(seq_len(nrow(productos)), function(i) {
    producto <- productos[i, ]
    archivos <- cem_archivos(producto)
    nacional <- archivos$entidad == "00"
    data.frame(
      proyecto = "sig_cem", year = producto$year, modulo = NA_character_, base = as.character(producto$resolucion),
      descripcion = paste0(producto$titulo, ", a ", producto$resolucion, " metros"), tablas = NA_character_,
      cobertura = if (any(nacional)) "nacional y por entidad" else "por entidad", formato = producto$formato,
      tamano_mb = round(sumar_bytes(cem_bytes(if (any(nacional)) archivos[nacional, ] else archivos)) / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
