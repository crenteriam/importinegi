# Registro de Uso del Suelo y Vegetacion ------------------------------------------
#
# Estas funciones arman las dos tablas del registro que usa sig_usyv():
#
#   usyv_productos  Series: clave, titulo, serie, año base (`year`), edicion del
#                   catalogo del INEGI, formato, ruta y bytes. Salen del servicio
#                   de productos del INEGI, salvo el año base, que se anota a mano
#                   (ver usyv_series()).
#   usyv_capas      Capas de cada serie: una fila por año y capa, con el nombre
#                   de su archivo en el zip (`archivo`, sin extension), el tamaño
#                   de su descarga (`bytes`, la suma de sus archivos comprimidos)
#                   y su tamaño sin comprimir. Salen del indice del zip de cada
#                   serie, que se lee sin descargar el producto.
#
# Se generan con el script data-raw/usyv.R; sig_usyv() no consulta el servicio.

# Consulta de los productos del programa de Uso del Suelo y Vegetacion (`prog`
# 3220) al servicio de productos del INEGI, el mismo del Marco Geoestadistico y
# de la Red Nacional de Caminos (ver marcogeo_api_url() y rnc_api_consulta()). Es
# el cuerpo que envia la pestaña "Descargas" de
# https://www.inegi.org.mx/programas/usyv/. El programa tiene mas de 600
# productos, casi todos mapas municipales: se piden por paginas, desde la 0. Suelos,
# que tiene mas de mil, usa la misma consulta con otro `programa` (ver
# suelos-registro.R). `entidad` elige los productos de una; "00" son los de todo el
# pais, que en Topografia son 33 de casi 24,500.
usyv_api_consulta <- function(pagina = 0, tam = usyv_api_tam(), programa = "3220", entidad = "") {
  paste0(
    "{\"enti\":\"", entidad, "\",\"muni\":\"\",\"loca\":\"\",\"tema\":null,\"titg\":null,\"esca\":null,\"form\":\"\",",
    "\"edic\":\"\",\"seri\":\"\",\"prog\":\"", programa, "\",\"clave\":\"\",\"rango\":\"\",\"busc\":\"\",\"tipoB\":2,",
    "\"adv\":false,\"wordag\":\"\",\"mkeys\":\"\",\"mageo\":\"\",\"formIncl\":\"\",\"formExcl\":\"\",",
    "\"orden\":4,\"desc\":true,\"pag\":", pagina, ",\"tam\":\"", tam, "\"}"
  )
}

# Productos por pagina. Es una funcion para poder sustituirla en las pruebas.
usyv_api_tam <- function() {
  100
}

# Productos que el servicio lista como parte de una serie y que sig_usyv() no
# ofrece. 889463173359 es la capa union de la serie VI que el INEGI publico sola en
# 2016: la funcion descarga la del Conjunto Nacional de 2017 (decision del
# autor, 24-dic-2026).
usyv_excluidos <- function() {
  "889463173359"
}

# Una pagina de la lista de productos del servicio.
usyv_api_pagina <- function(pagina, programa = "3220", entidad = "") {
  solicitud <- httr2::req_body_raw(
    inegi_solicitud(marcogeo_api_url()), usyv_api_consulta(pagina, programa = programa, entidad = entidad),
    type = "application/json"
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
  contenido$list$mapas
}

# Todos los productos del programa que lista el servicio. La ultima pagina es la
# que trae menos productos que los pedidos o ninguno nuevo. La pagina 1 puede
# repetir la 0, por si el servicio las cuenta desde la 1: no termina la lista.
usyv_api_mapas <- function(programa = "3220", entidad = "") {
  mapas <- list()
  claves <- character()
  for (pagina in 0:99) {
    nuevos <- usyv_api_pagina(pagina, programa, entidad)
    propias <- vapply(nuevos, function(mapa) as.character(mapa$key %||% NA), character(1))
    ineditos <- !propias %in% claves
    mapas <- c(mapas, nuevos[ineditos])
    claves <- c(claves, propias[ineditos])
    if (length(nuevos) < usyv_api_tam() || (pagina > 1 && !any(ineditos))) {
      return(mapas)
    }
  }
  detener("El servicio de productos del INEGI no termina de listar los productos del programa.")
}

# Numero de la serie que nombra el titulo de un producto ("Serie VII"), o NA.
usyv_serie_titulo <- function(titulo) {
  texto <- normalizar_texto(titulo)
  hallada <- regmatches(texto, regexpr("(^| )serie [ivxl]+( |$)", texto))
  if (length(hallada) == 0) NA_character_ else toupper(sub("^ *serie ", "", trimws(hallada)))
}

# Convierte la lista de productos del servicio en una tabla con los de las
# series, en shapefile. Quedan fuera los mapas municipales, que son imagenes, y
# la vegetacion primaria a escala 1:1 000 000, que no pertenece a una serie.
# `series` da el año base de cada serie; el de una que no esta queda en NA.
usyv_api_a_tabla <- function(mapas, series = usyv_series()) {
  filas <- lapply(mapas, function(mapa) {
    titulo <- mapa$titulo %||% ""
    serie <- usyv_serie_titulo(titulo)
    if (is.na(serie)) {
      return(NULL)
    }
    for (formato in mapa$formatos) {
      ruta <- formato$url$valor
      if (identical(tolower(formato$extension %||% ""), "shp") && is.character(ruta) && nzchar(ruta)) {
        return(data.frame(
          clave = as.character(mapa$key %||% NA),
          titulo = titulo,
          serie = serie,
          year = series$year[match(serie, series$serie)],
          edicion = suppressWarnings(as.integer(mapa$edicion %||% NA)),
          formato = "shp",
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
      clave = character(), titulo = character(), serie = character(), year = integer(), edicion = integer(),
      formato = character(), ruta = character(), stringsAsFactors = FALSE
    ))
  }
  tabla <- tabla[order(as.integer(utils::as.roman(tabla$serie)), tabla$edicion, tabla$clave), ]
  rownames(tabla) <- NULL
  tabla
}

# Tabla `usyv_productos`: los productos de las series con su tamaño exacto, que
# se le pregunta al servidor. El del servicio viene redondeado y, en la serie II,
# mal: dice 13.82 MB y el archivo pesa 319.39. `bytes` queda en NA si la
# direccion de un producto no responde con un zip.
usyv_registro_productos <- function(silencioso = FALSE, series = usyv_series()) {
  tabla <- usyv_api_a_tabla(usyv_api_mapas(), series)
  tabla <- tabla[!tabla$clave %in% usyv_excluidos(), ]
  rownames(tabla) <- NULL
  if (!silencioso) {
    message("Series de Uso del Suelo y Vegetaci\u00f3n en el servicio del INEGI: ", nrow(tabla), ".")
  }
  tabla$bytes <- vapply(tabla$ruta, marcogeo_sondear, numeric(1), USE.NAMES = FALSE)
  tabla
}

# Capa del vocabulario que corresponde al nombre de un archivo del INEGI, o NA si
# no sigue ninguna de sus formas:
#
#   us250s3v, us250s2v_lcc, usv250s6v   Series I a VI: la ultima letra es la capa.
#   usv250s6_union, usv250s8_union      Capa union de las series VI y VIII.
#   cdv_usuev250sVII_cnal               La unica capa de la serie VII.
usyv_nombre_capa <- function(archivo) {
  nombre <- tolower(archivo)
  if (grepl("^usv?250s[0-9]+_union$", nombre) || grepl("^cdv_usuev250s[ivxl]+_cnal$", nombre)) {
    return("union")
  }
  partes <- regmatches(nombre, regexec("^usv?250s([0-9]+)([a-z])(_lcc)?$", nombre))[[1]]
  if (length(partes) == 0) {
    return(NA_character_)
  }
  if (partes[3] == "a") {
    # La "a" son las actividades en la serie II y el aspecto de matorral desde la III
    return(if (partes[2] == "2") "actividades" else "aspecto_matorral")
  }
  vocabulario <- usyv_vocabulario()
  vocabulario$capa[match(partes[3], vocabulario$letra)]
}

# Tabla `usyv_capas` de los productos indicados (filas de `usyv_productos`). De
# cada serie lee el indice de su zip, con una o dos solicitudes parciales, y
# anota cada shapefile que contiene. `capa` queda en NA si el nombre del archivo
# no sigue las formas conocidas.
usyv_registro_capas <- function(productos, silencioso = FALSE) {
  filas <- list()
  # Productos que el servidor envio completos por no atender la solicitud
  # parcial: no se conservan
  completos <- character()
  on.exit(unlink(completos), add = TRUE)
  for (i in seq_len(nrow(productos))) {
    producto <- productos[i, ]
    if (!silencioso) {
      message("Leyendo el \u00edndice de la serie ", producto$serie, " ...")
    }
    fuente <- zip_fuente_remota(producto$ruta, tempfile("importinegi_", fileext = ".zip"))
    if (isTRUE(fuente$completa)) {
      completos <- c(completos, fuente$ruta)
    }
    indice <- zip_fuente_indice(fuente)
    archivos <- unique(sub("[.]shp$", "", basename(grep("[.]shp$", indice$nombre, value = TRUE, ignore.case = TRUE)),
                           ignore.case = TRUE))
    for (archivo in archivos) {
      partes <- usyv_archivos_capa(indice, archivo)
      filas[[length(filas) + 1]] <- data.frame(
        year = producto$year, capa = usyv_nombre_capa(archivo), archivo = archivo, bytes = sum(partes$comprimido),
        bytes_sin_comprimir = sum(partes$tamano), stringsAsFactors = FALSE
      )
    }
  }
  tabla <- do.call(rbind, filas)
  if (is.null(tabla)) {
    return(data.frame(
      year = integer(), capa = character(), archivo = character(), bytes = numeric(),
      bytes_sin_comprimir = numeric(), stringsAsFactors = FALSE
    ))
  }
  tabla <- tabla[order(tabla$year, match(tabla$capa, usyv_vocabulario()$capa), tabla$archivo), ]
  rownames(tabla) <- NULL
  tabla
}
