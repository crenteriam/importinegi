# Consulta del registro de bases de datos ---------------------------------------
#
# El registro dice que ediciones hay, donde estan y como se llaman sus archivos
# y sus tablas. Las funciones de descarga y bases_importinegi() toman de ahi
# todo lo que ofrecen; el codigo dice como se lee cada archivo y que se
# devuelve (reglas D-1 y D-11).
#
# Se publica en GitHub, en un solo archivo de texto (registro/v1/registro.json),
# y el paquete lo consulta una vez al dia como maximo. Asi, una edicion nueva o
# una direccion corregida llega a quien ya tiene el paquete, sin cambiar de
# version. Si una consulta falla, sigue la siguiente:
#
#   1. El sitio del paquete, en GitHub.
#   2. jsDelivr, un servicio que copia los repositorios publicos de GitHub.
#   3. Los lugares que haya anunciado el ultimo registro consultado.
#   4. La ultima copia consultada, que se guarda en la carpeta que R reserva
#      para el paquete en la computadora del usuario.
#   5. La copia que trae el paquete (el objeto interno `registro_interno`).
#
# Siempre gana el registro mas reciente: un respaldo atrasado no hace
# retroceder a nadie. Ninguna funcion se detiene porque el registro no se pueda
# consultar.
#
# Las tablas se editan en los CSV de data-raw; data-raw/armar.R arma con ellas
# el archivo que se publica y la copia interna.

# Copia del registro que trae el paquete: una lista de tablas. El atributo
# "generado" es la fecha del registro, y "direcciones", los lugares donde se
# publica.
registro_paquete <- function() {
  registro_interno
}

# Forma de las tablas. Si cambia, el registro se publica en otra carpeta
# (registro/v2) y la anterior se conserva para las versiones ya instaladas.
registro_esquema <- function() {
  1L
}

# TRUE si solo se usa la copia que trae el paquete: cuando el usuario lo pide
# (options(importinegi.registro = "paquete")) y en R CMD check, donde los
# ejemplos y las pruebas no deben consultar la red ni dejar archivos en la
# computadora.
registro_sin_consulta <- function() {
  valor <- getOption("importinegi.registro", "github")
  if (!is.character(valor) || length(valor) != 1 || !valor %in% c("github", "paquete")) {
    detener("La opci\u00f3n `importinegi.registro` debe ser \"github\" (por omisi\u00f3n) o \"paquete\".")
  }
  valor == "paquete" || nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_"))
}

# Lugares donde se busca el registro, en orden: los que conoce esta version del
# paquete y los que anuncio el ultimo registro consultado (`guardado`). Con
# estos se puede agregar o cambiar un respaldo sin publicar otra version. La
# opcion importinegi.registro_url sustituye a los primeros, para las pruebas y
# para probar un registro antes de publicarlo; acepta tambien un archivo local.
registro_direcciones <- function(guardado = NULL) {
  propias <- getOption("importinegi.registro_url") %||% attr(registro_paquete(), "direcciones")
  unique(c(propias, attr(guardado, "direcciones")))
}

# Lectura y revision -------------------------------------------------------------

# Columnas que no son texto, con el mismo nombre y el mismo tipo en todas las
# tablas.
registro_clases <- function() {
  c(
    edicion = "integer", id_api = "integer", anio = "integer", year = "integer", mes = "integer", scian = "integer",
    resolucion = "integer", parte = "integer", hasta = "integer", oeste = "numeric", norte = "numeric",
    bytes = "numeric", bytes_capa = "numeric", bytes_sin_comprimir = "numeric", bytes_rocas = "numeric",
    bytes_estructuras = "numeric", bytes_sitios_geologicos = "numeric"
  )
}

# Da a cada columna su tipo. En las columnas de numeros, la celda vacia es NA.
registro_tipificar <- function(tabla) {
  clases <- registro_clases()
  for (columna in intersect(names(tabla), names(clases))) {
    convertir <- if (clases[[columna]] == "integer") as.integer else as.numeric
    tabla[[columna]] <- suppressWarnings(convertir(tabla[[columna]]))
  }
  tabla
}

# Tabla de un registro ya leido, con las columnas que usa el paquete, o NULL si
# le falta alguna o si sus filas estan incompletas.
registro_armar_tabla <- function(crudo, columnas) {
  if (!is.list(crudo) || !all(columnas %in% crudo$columnas)) {
    return(NULL)
  }
  filas <- crudo$filas
  if (length(filas) == 0) {
    filas <- matrix(character(), nrow = 0, ncol = length(crudo$columnas))
  }
  if (!is.matrix(filas) || !is.character(filas) || ncol(filas) != length(crudo$columnas)) {
    return(NULL)
  }
  tabla <- as.data.frame(filas, stringsAsFactors = FALSE)
  names(tabla) <- crudo$columnas
  registro_tipificar(tabla[columnas])
}

# TRUE si todas las direcciones completas que traen las tablas son del INEGI.
registro_es_del_inegi <- function(tablas) {
  textos <- unlist(lapply(tablas, function(tabla) {
    unlist(tabla[vapply(tabla, is.character, logical(1))], use.names = FALSE)
  }), use.names = FALSE)
  direcciones <- textos[grepl("://", textos, fixed = TRUE)]
  all(grepl("^https://([a-z0-9-]+[.])*inegi[.]org[.]mx/", direcciones))
}

# Lee un registro, comprimido o sin comprimir, y lo revisa. Devuelve NULL si no
# es un registro completo que esta version del paquete entienda: un archivo
# cortado, la pagina de otro sitio, otra forma de las tablas o una direccion
# que no es del INEGI. `modelo` es el registro del que se toman las tablas y las
# columnas que debe traer; las demas se ignoran.
registro_leer <- function(ruta, modelo = registro_paquete()) {
  crudo <- tryCatch(
    suppressWarnings({
      conexion <- gzfile(ruta, "rb")
      on.exit(close(conexion), add = TRUE)
      jsonlite::fromJSON(paste(readLines(conexion, encoding = "UTF-8"), collapse = "\n"))
    }),
    error = function(e) NULL
  )
  if (!is.list(crudo) || !identical(as.integer(crudo$esquema), registro_esquema()) ||
      !is.character(crudo$fecha) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", crudo$fecha[1])) {
    return(NULL)
  }
  tablas <- list()
  for (nombre in names(modelo)) {
    tabla <- registro_armar_tabla(crudo$tablas[[nombre]], names(modelo[[nombre]]))
    # La unica tabla que puede estar vacia es la de las versiones
    if (is.null(tabla) || (nrow(tabla) == 0 && nombre != "versiones")) {
      return(NULL)
    }
    tablas[[nombre]] <- tabla
  }
  if (!registro_es_del_inegi(tablas)) {
    return(NULL)
  }
  direcciones <- as.character(unlist(crudo$direcciones))
  attr(tablas, "generado") <- crudo$fecha
  attr(tablas, "direcciones") <- direcciones[startsWith(direcciones, "https://")]
  tablas
}

# Consulta en linea --------------------------------------------------------------

# Pide el registro a una direccion y dice si lo recibio. No reintenta ni avisa:
# si una falla, se consulta la siguiente. Por eso no usa inegi_ejecutar(), que
# es para los archivos del INEGI (regla D-2). Los limites son cortos para que
# nadie espere: 5 segundos para conectar y 5 sin recibir datos.
registro_pedir <- function(direccion, destino) {
  if (file.exists(direccion)) {
    return(file.copy(direccion, destino, overwrite = TRUE))
  }
  solicitud <- httr2::req_user_agent(httr2::request(direccion), inegi_agente())
  solicitud <- httr2::req_options(
    solicitud, connecttimeout = 5, low_speed_limit = 1000, low_speed_time = 5, timeout = 60
  )
  solicitud <- httr2::req_error(solicitud, is_error = function(respuesta) FALSE)
  respuesta <- tryCatch(httr2::req_perform(solicitud, path = destino), error = function(e) NULL)
  !is.null(respuesta) && httr2::resp_status(respuesta) == 200
}

# Ultima copia consultada. Es un solo archivo, de unos 270 KB, que se sustituye
# en cada consulta: la unica excepcion a la regla de no guardar nada en la
# computadora si el usuario no activa la copia local (reglas R-5 y D-4).
registro_ruta_copia <- function() {
  file.path(tools::R_user_dir("importinegi", which = "cache"), "registro.json.gz")
}

# Guarda la copia. Se escribe completa con otro nombre y despues toma el suyo,
# para que una sesion interrumpida o dos al mismo tiempo no la dejen a medias.
# Si la carpeta no se puede escribir, no pasa nada: el registro ya esta en la
# memoria de la sesion.
registro_guardar_copia <- function(archivo) {
  destino <- registro_ruta_copia()
  nuevo <- tempfile("registro_", tmpdir = dirname(destino))
  tryCatch(
    suppressWarnings({
      dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
      conexion <- gzfile(nuevo, "wb")
      tryCatch(writeBin(readBin(archivo, "raw", file.size(archivo)), conexion), finally = close(conexion))
      file.rename(nuevo, destino)
    }),
    error = function(e) FALSE
  )
  unlink(nuevo)
  invisible(NULL)
}

# TRUE si el registro se consulto hace menos de un dia.
registro_copia_vigente <- function(copia) {
  horas <- as.numeric(difftime(Sys.time(), file.mtime(copia), units = "hours"))
  !is.na(horas) && abs(horas) < 24
}

# TRUE si un registro es anterior a la copia que trae el paquete: por su fecha o
# porque le falta un proyecto que la copia tiene. Al registro se le agregan
# proyectos y no se le quitan (regla D-13), asi que el que no los trae todos es
# de antes de la funcion que los descarga, aunque lleve la fecha del mismo dia.
registro_es_anterior <- function(registro) {
  propio <- registro_paquete()
  attr(registro, "generado") < attr(propio, "generado") ||
    !all(propio$archivos$proyecto %in% registro$archivos$proyecto)
}

# Elige el registro: la ultima copia consultada, si es de hoy; si no, la primera
# respuesta en linea que no sea anterior a lo que ya hay en la computadora, y si
# ninguna sirve, lo mas reciente que hay en ella. El atributo "vence" es la hora
# en que hay que consultarlo otra vez: un dia despues, o una hora si no se pudo.
registro_elegir <- function() {
  fecha <- function(registro) attr(registro, "generado")
  vence <- function(registro, horas) {
    attr(registro, "vence") <- Sys.time() + horas * 3600
    registro
  }
  copia <- registro_ruta_copia()
  guardado <- if (file.exists(copia)) registro_leer(copia)
  de_copia <- !is.null(guardado) && !registro_es_anterior(guardado)
  mejor <- if (de_copia) guardado else registro_paquete()
  if (!is.null(guardado) && registro_copia_vigente(copia)) {
    return(vence(mejor, 24))
  }

  recibido <- tempfile("registro_")
  on.exit(unlink(recibido), add = TRUE)
  respondio <- FALSE
  for (direccion in registro_direcciones(guardado)) {
    en_linea <- if (registro_pedir(direccion, recibido)) registro_leer(recibido)
    if (is.null(en_linea)) {
      next
    }
    respondio <- TRUE
    if (fecha(en_linea) >= fecha(mejor) && !registro_es_anterior(en_linea)) {
      registro_guardar_copia(recibido)
      return(vence(en_linea, 24))
    }
  }
  if (!respondio) {
    message(
      "No se pudo consultar en l\u00ednea el registro de bases de datos: se usa ",
      if (de_copia) "la \u00faltima copia consultada" else "la copia que trae el paquete", ", del ", fecha(mejor),
      ". Puede faltar lo que se agreg\u00f3 despu\u00e9s."
    )
  }
  vence(mejor, if (respondio) 24 else 1)
}

# Registro que usa la sesion. Se elige la primera vez que hace falta y se
# conserva en la memoria; nunca se consulta al cargar el paquete.
registro_vigente <- function() {
  if (registro_sin_consulta()) {
    return(registro_paquete())
  }
  registro <- memoria_obtener("registro_vigente")
  if (is.null(registro) || Sys.time() >= attr(registro, "vence")) {
    registro <- memoria_guardar("registro_vigente", registro_elegir())
  }
  registro
}

# Tablas -------------------------------------------------------------------------

# Una tabla del registro: `archivos`, `poblacion_bases`, `mg_ediciones`...
registro_tabla <- function(nombre) {
  registro_vigente()[[nombre]]
}

# Archivos que lista el servicio de descargas del INEGI, una fila por archivo y
# formato. La opcion importinegi.registro_archivos sustituye la tabla por otra
# (solo para pruebas).
registro_inegi <- function() {
  getOption("importinegi.registro_archivos") %||% registro_tabla("archivos")
}

# Fecha del registro, como texto.
registro_generado <- function() {
  attr(getOption("importinegi.registro_archivos"), "generado") %||% attr(registro_vigente(), "generado")
}

# Texto con la fecha del registro, para los errores de lo que no esta en el.
registro_sello <- function() {
  paste0(" Registro consultado: ", registro_generado(), ".")
}

# Partes con nombre de una expresion regular: con "(?<year>[0-9]{4})" devuelve
# una tabla con la columna `year` y una fila por texto, o NA si no coincide.
registro_partes <- function(textos, patron) {
  hallado <- regexpr(patron, textos, perl = TRUE)
  inicio <- attr(hallado, "capture.start")
  largo <- attr(hallado, "capture.length")
  nombres <- colnames(inicio)
  partes <- lapply(which(nzchar(nombres)), function(i) {
    ifelse(hallado == -1, NA_character_, substr(textos, inicio[, i], inicio[, i] + largo[, i] - 1))
  })
  as.data.frame(stats::setNames(partes, nombres[nzchar(nombres)]), stringsAsFactors = FALSE)
}

# Pone valores en una direccion del registro: "enoe_{year}" con year = 2026 es
# "enoe_2026".
registro_llenar <- function(patron, ...) {
  valores <- list(...)
  for (nombre in names(valores)) {
    patron <- gsub(paste0("{", nombre, "}"), valores[[nombre]], patron, fixed = TRUE)
  }
  patron
}

# Ediciones que esta version no lee ------------------------------------------------

# Cuando el INEGI cambia la forma de los archivos de una edicion, el registro
# dice en la tabla `versiones` desde que version del paquete se lee (regla
# D-14). `funcion`, `year` y `detalle` son las columnas proyecto, year y base de
# bases_importinegi(); con `detalle` vacio, son todas las bases del año.
#
# Devuelve la version que pide cada edicion, o "" si la instalada la lee. Con
# detalle = NULL basta que la pida una de las bases del año.
registro_pide_version <- function(funcion, year, detalle = NULL) {
  versiones <- registro_tabla("versiones")
  instalada <- utils::packageVersion("importinegi")
  versiones <- versiones[package_version(versiones$version) > instalada, , drop = FALSE]
  pide <- rep("", length(year))
  for (i in seq_len(nrow(versiones))) {
    de_la_base <- if (is.null(detalle) || versiones$detalle[i] == "") TRUE else detalle == versiones$detalle[i]
    pide[funcion == versiones$funcion[i] & year == versiones$year[i] & de_la_base] <- versiones$version[i]
  }
  pide
}

# TRUE en las ediciones que esta version lee.
registro_se_lee <- function(funcion, year, detalle = NULL) {
  !nzchar(registro_pide_version(funcion, year, detalle))
}

# Detiene la funcion si la edicion pedida existe, pero necesita una version
# posterior del paquete.
registro_exigir_version <- function(funcion, year, detalle = NULL) {
  pide <- registro_pide_version(funcion, year, detalle)
  if (nzchar(pide)) {
    detener(
      "La edici\u00f3n ", year, if (!is.null(detalle)) paste0(" (", detalle, ")"), " de ", funcion,
      "() necesita la versi\u00f3n ", pide, " de importinegi o una posterior, y tienes la ",
      utils::packageVersion("importinegi"), ". Actualiza el paquete con install.packages(\"importinegi\")."
    )
  }
  invisible(NULL)
}

# Aviso de bases_importinegi() cuando el registro tiene ediciones que piden una
# version posterior del paquete. No salen en la tabla, porque esta version no las
# puede descargar.
registro_avisar_versiones <- function(funciones, years = NULL) {
  versiones <- registro_tabla("versiones")
  pide <- nzchar(registro_pide_version(versiones$funcion, versiones$year, versiones$detalle))
  versiones <- versiones[pide & versiones$funcion %in% funciones, , drop = FALSE]
  if (!is.null(years)) {
    versiones <- versiones[versiones$year %in% years, , drop = FALSE]
  }
  if (nrow(versiones) > 0) {
    ediciones <- paste0(
      versiones$funcion, "() ", versiones$year, ifelse(nzchar(versiones$detalle), paste0(" ", versiones$detalle), ""),
      " (desde la versi\u00f3n ", versiones$version, ")"
    )
    message(
      "Tienes la versi\u00f3n ", utils::packageVersion("importinegi"), " de importinegi, que todav\u00eda no lee estas ",
      "ediciones: ", paste(ediciones, collapse = ", "), ". Para descargarlas, actualiza el paquete con ",
      "install.packages(\"importinegi\")."
    )
  }
  invisible(NULL)
}

# Direcciones y tamanos ------------------------------------------------------------

# Direccion de descarga de cada fila del registro. Se arma con la ruta y el
# sufijo del formato para que respete la direccion base del sitio.
registro_url <- function(filas) {
  url <- as.character(filas$url)
  con_ruta <- !is.na(filas$ruta) & nzchar(filas$ruta)
  url[con_ruta] <- inegi_url(paste0("/contenidos", filas$ruta[con_ruta], filas$sufijo[con_ruta]))
  url
}

# Suma de los tamanos de varios archivos, en bytes enteros. Los bytes del
# registro se calculan con el texto que publica el INEGI ("6.49 MB") y tienen
# decimales. Al sumarlos tal cual, el ultimo bit del resultado depende de la
# plataforma (de si R suma con mas precision que la de un numero doble), y un
# total que cae justo a la mitad (813.95 MB) se redondeaba a 814.0 en unos
# equipos y a 813.9 en otros. La suma de bytes enteros es exacta en todos.
sumar_bytes <- function(bytes) {
  sum(round(bytes), na.rm = TRUE)
}

# Tamano en bytes como texto para los mensajes ("362 MB", "1.2 GB").
tamano_texto <- function(bytes) {
  bytes <- sumar_bytes(bytes)
  if (bytes >= 1024^3) {
    paste(format(round(bytes / 1024^3, 1), nsmall = 1), "GB")
  } else if (bytes >= 10 * 1024^2) {
    paste(round(bytes / 1024^2), "MB")
  } else if (bytes >= 1024^2) {
    paste(format(round(bytes / 1024^2, 1), nsmall = 1), "MB")
  } else {
    paste(max(1, round(bytes / 1024)), "KB")
  }
}
