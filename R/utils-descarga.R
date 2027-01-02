# Utilidades internas: descargas del sitio del INEGI ---------------------------
#
# Opciones que el usuario puede ajustar con options():
#   importinegi.timeout   Segundos maximos por descarga (por omision, 7200).
#   importinegi.intentos  Numero de intentos por descarga (por omision, 3).
#   importinegi.espera    Segundos de espera entre intentos (por omision, 2).
#   importinegi.cache     TRUE para conservar las descargas entre sesiones.
#   importinegi.cache_dir Carpeta de la copia local.
#   importinegi.registro  "paquete" para no consultar el registro en linea (ver
#                         registro_sin_consulta()).
# Las opciones se validan al leerlas (inegi_opcion(), inegi_cache() e
# inegi_cache_dir()): un valor que no sirve se dice antes de descargar.
#   importinegi.base      Direccion base del sitio (solo para pruebas).

inegi_base <- function() {
  getOption("importinegi.base", "https://www.inegi.org.mx")
}

# Convierte una ruta del sitio en una URL completa y pasa a https las
# direcciones antiguas del INEGI que usaban http.
inegi_url <- function(ruta) {
  ruta <- as.character(ruta)
  es_url <- grepl("^https?://", ruta)
  ruta[es_url] <- sub("^http://([^/]*inegi\\.org\\.mx)", "https://\\1", ruta[es_url])
  ruta[!es_url] <- paste0(inegi_base(), "/", sub("^/+", "", ruta[!es_url]))
  ruta
}

# Con que se identifica el paquete en sus solicitudes.
inegi_agente <- function() {
  paste0("importinegi/", utils::packageVersion("importinegi"), " (https://github.com/crenteriam/importinegi)")
}

# Solicitud base: agente de usuario del paquete, limites de tiempo y sin
# convertir en error los codigos HTTP (se revisan despues, con mensajes propios).
inegi_solicitud <- function(url) {
  solicitud <- httr2::request(url)
  solicitud <- httr2::req_user_agent(solicitud, inegi_agente())
  # Se pide el contenido sin comprimir y se le indica a curl que no intente
  # decodificarlo. El catalogo de la Red Nacional de Metadatos responde con la
  # cabecera "Content-Encoding: UTF-8", que no es valida: los navegadores la
  # ignoran, pero curl la rechaza ("Unrecognized content encoding type") si
  # la decodificacion automatica esta activa.
  solicitud <- httr2::req_headers(solicitud, `Accept-Encoding` = "identity")
  solicitud <- httr2::req_options(
    solicitud,
    connecttimeout = 30,
    low_speed_limit = 1,
    low_speed_time = 60,
    timeout = inegi_opcion("importinegi.timeout", 7200, 1),
    http_content_decoding = 0L
  )
  httr2::req_error(solicitud, is_error = function(respuesta) FALSE)
}

# Valor de una opcion numerica, ya validado.
inegi_opcion <- function(nombre, omision, minimo, entero = FALSE) {
  valor <- getOption(nombre, omision)
  valido <- is.numeric(valor) && length(valor) == 1 && !is.na(valor) && is.finite(valor) &&
    valor >= minimo && (!entero || valor == trunc(valor))
  if (!valido) {
    detener(
      "La opci\u00f3n `", nombre, "` debe ser un n\u00famero", if (entero) " entero", " de ", minimo,
      " o m\u00e1s. Su valor por omisi\u00f3n es ", omision, ": options(", nombre, " = ", omision, ")."
    )
  }
  valor
}

# TRUE si el usuario activo la copia local entre sesiones.
inegi_cache <- function() {
  valor <- getOption("importinegi.cache", FALSE)
  if (!is.logical(valor) || length(valor) != 1 || is.na(valor)) {
    detener("La opci\u00f3n `importinegi.cache` debe ser TRUE o FALSE.")
  }
  valor
}

# Motivo de una falla de conexion, en español, con el texto original de curl
# entre parentesis. `clase` distingue lo que no tiene caso reintentar: "tiempo"
# (se agoto el tiempo maximo de la descarga), "disco" (no se pudo escribir el
# archivo) y "tamano" (la respuesta declara mas bytes que los pedidos: el
# servidor no acepto una descarga parcial).
inegi_motivo <- function(error) {
  origen <- if (inherits(error$parent, "condition")) error$parent else error
  detalle <- trimws(gsub("[[:space:]]+", " ", conditionMessage(origen)))
  reglas <- list(
    c("Maximum file size exceeded|maximum allowed file size", "tamano", "la respuesta mide m\u00e1s que lo pedido"),
    c("Failed to open file|Failed writing|Failure writing|No space left", "disco", "no se pudo escribir el archivo"),
    c("Operation timed out after", "tiempo", "se agot\u00f3 el tiempo m\u00e1ximo de la descarga"),
    c("Operation too slow", "red", "el servidor dej\u00f3 de enviar datos"),
    c("resolve host|Resolving timed out", "red", "no se encontr\u00f3 el servidor: revisa tu conexi\u00f3n a internet"),
    c("Connection timed out|Connection timeout|Timeout was reached", "red", "el servidor no respondi\u00f3"),
    c("Couldn.t connect|Could not connect|Failed to connect|Connection refused", "red",
      "no se pudo conectar con el servidor"),
    c("Recv failure|Send failure|Connection reset|transfer closed|Empty reply|partial file|unexpected eof", "red",
      "la conexi\u00f3n se interrumpi\u00f3")
  )
  for (regla in reglas) {
    if (grepl(regla[1], detalle, ignore.case = TRUE)) {
      return(list(clase = regla[2], texto = paste0(regla[3], " (", detalle, ")")))
    }
  }
  list(clase = "red", texto = detalle)
}

# Segundos que el servidor pide esperar antes de repetir la solicitud (cabecera
# Retry-After), con un tope de un minuto. 0 si no la envia o si no es un numero.
inegi_retry_after <- function(respuesta) {
  cabecera <- httr2::resp_header(respuesta, "Retry-After")
  valor <- suppressWarnings(as.numeric(if (is.null(cabecera)) NA else cabecera))
  if (length(valor) != 1 || is.na(valor) || valor < 0) 0 else min(valor, 60)
}

# Ejecuta la solicitud. Reintenta cuando falla la conexion o cuando el servidor
# responde con un error temporal, y avisa de cada reintento. No reintenta lo que
# repetir no arregla: el tiempo maximo agotado, un archivo que no se pudo
# escribir y una descarga parcial que el servidor no acepto (esta ultima se
# señala con un error de la clase "importinegi_sin_parcial", para que quien la
# pidio descargue el archivo completo).
inegi_ejecutar <- function(solicitud, destino = NULL) {
  intentos <- inegi_opcion("importinegi.intentos", 3, 1, entero = TRUE)
  espera <- inegi_opcion("importinegi.espera", 2, 0)
  temporales <- c(408, 429, 500, 502, 503, 504)
  motivo <- ""
  for (intento in seq_len(intentos)) {
    pausa <- espera * intento
    respuesta <- tryCatch(
      httr2::req_perform(solicitud, path = destino),
      error = function(e) e
    )
    if (inherits(respuesta, "error")) {
      causa <- inegi_motivo(respuesta)
      if (causa$clase == "tamano") {
        stop(structure(
          class = c("importinegi_sin_parcial", "error", "condition"),
          list(
            message = paste0("El servidor del INEGI no acept\u00f3 la descarga parcial de ", solicitud$url, "."),
            call = NULL
          )
        ))
      }
      if (causa$clase == "tiempo") {
        limite <- inegi_opcion("importinegi.timeout", 7200, 1)
        detener(
          "La descarga de ", solicitud$url, " no termin\u00f3 en el tiempo m\u00e1ximo de ", limite, " segundos. ",
          "Con una conexi\u00f3n lenta, ampl\u00eda ese tiempo y repite la llamada: options(importinegi.timeout = ",
          limite * 2, ")."
        )
      }
      if (causa$clase == "disco") {
        detener(
          "No se pudo guardar la descarga de ", solicitud$url, if (!is.null(destino)) paste0(" en ", destino),
          ": ", causa$texto, ". Revisa que la carpeta exista, que se pueda escribir en ella y que el disco ",
          "tenga espacio."
        )
      }
      motivo <- causa$texto
    } else {
      estado <- httr2::resp_status(respuesta)
      if (!estado %in% temporales) {
        return(respuesta)
      }
      motivo <- paste0("el servidor respondi\u00f3 con el c\u00f3digo ", estado)
      pausa <- max(pausa, inegi_retry_after(respuesta))
    }
    if (intento < intentos) {
      message(
        "No se complet\u00f3 la solicitud: ", motivo, ". Intento ", intento + 1, " de ", intentos,
        if (pausa > 0) paste0(" en ", format(pausa), " s"), " ..."
      )
      Sys.sleep(pausa)
    }
  }
  detener(
    "No se pudo completar la solicitud a ", solicitud$url, " despu\u00e9s de ",
    intentos, if (intentos == 1) " intento: " else " intentos: ", motivo, ". ",
    "Revisa tu conexi\u00f3n a internet o intenta m\u00e1s tarde."
  )
}

# Error de un archivo que el INEGI no tiene publicado. Es de la clase
# "importinegi_no_publicado", para quien pueda buscarlo en otra direccion (ver
# denue_descargar()).
detener_no_publicado <- function(url) {
  stop(structure(
    class = c("importinegi_no_publicado", "error", "condition"),
    list(
      message = paste0(
        "El INEGI no tiene publicado el archivo ", url, " ",
        "(su sitio respondi\u00f3 con una p\u00e1gina de \"no encontrado\"). ",
        "Es posible que la direcci\u00f3n haya cambiado; puedes reportarlo en ",
        "https://github.com/crenteriam/importinegi/issues"
      ),
      call = NULL
    )
  ))
}

# Un zip valido empieza con la firma "PK".
es_zip <- function(archivo) {
  if (!file.exists(archivo) || file.size(archivo) < 4) {
    return(FALSE)
  }
  firma <- readBin(archivo, what = "raw", n = 4)
  identical(firma[1:2], as.raw(c(0x50, 0x4b))) &&
    as.integer(firma[3]) %in% c(3L, 5L, 7L)
}

# Un Excel de los anteriores a 2007 (.xls) no es un zip: empieza con D0 CF 11 E0.
es_xls <- function(archivo) {
  file.exists(archivo) && file.size(archivo) >= 512 &&
    identical(readBin(archivo, what = "raw", n = 4), as.raw(c(0xd0, 0xcf, 0x11, 0xe0)))
}

# Carpeta de la copia local de descargas (solo se usa si el usuario lo pide).
# Se quitan las barras del final: con "D:/", la ruta de un archivo quedaria como
# "D://contenidos/..." y Windows no crea esa carpeta.
inegi_cache_dir <- function() {
  carpeta <- getOption("importinegi.cache_dir", tools::R_user_dir("importinegi", which = "cache"))
  if (!is.character(carpeta) || length(carpeta) != 1 || is.na(carpeta) || !nzchar(carpeta)) {
    detener("La opci\u00f3n `importinegi.cache_dir` debe ser la ruta de una carpeta (un solo texto).")
  }
  sub("[/\\\\]+$", "", carpeta)
}

# Nombre con que el INEGI publica un archivo ya descargado, para los mensajes:
# la descarga se guarda con un nombre temporal ("importinegi_58f2.zip") que no
# le dice nada a quien lee el error.
nombre_inegi <- function(archivo) {
  nombre <- memoria_obtener(paste0("origen:", archivo))
  if (is.null(nombre)) basename(archivo) else nombre
}

# Nombre del archivo que esta en una direccion, para los mensajes. Casi siempre es lo
# ultimo de la ruta; en la aplicacion del Continuo de Elevaciones Mexicano va en un
# parametro ("DownloadFile.do?res=15&file=e01_cem_r15_v4_tif.zip"), y en la de
# Topografia, en otro ("archivo?ruta=cnit50k_01&nombre=cnit50k_01_shp.zip").
nombre_url <- function(url) {
  sub("^.*[?&](file|nombre)=", "", basename(url))
}

# Archivo donde se recibe una descarga antes de darle su nombre final. Es
# distinto en cada llamada: dos sesiones de R que comparten la carpeta de la
# copia local no escriben en el mismo archivo.
ruta_parcial <- function(destino) {
  tempfile(pattern = paste0(basename(destino), "."), tmpdir = dirname(destino), fileext = ".parcial")
}

ruta_cache <- function(url) {
  relativa <- sub("^https?://[^/]+/", "", url)
  relativa <- gsub("[^A-Za-z0-9._/-]", "_", relativa)
  file.path(inegi_cache_dir(), relativa)
}

# Descarga un archivo del INEGI y devuelve su ruta local.
#
# El sitio del INEGI responde con una pagina "no encontrada" y codigo 200 cuando
# un archivo no existe, asi que para los zip se verifica el contenido recibido.
# Los XLSX tambien son zip, asi que se verifican igual, y los XLS, con el inicio
# del archivo (es_xls()). Ademas se comprueba que
# el zip este completo (zip_completo()): una descarga cortada empieza como un
# zip y no tiene su final. Si llega incompleta, se repite; una copia local
# incompleta se descarta y se descarga de nuevo.
inegi_descargar <- function(url, destino = NULL, tamano = NULL, silencioso = FALSE,
                            cache = inegi_cache()) {
  url <- inegi_url(url)
  # Valida la opcion aunque `cache` se indique en la llamada
  inegi_cache()
  espera_zip <- grepl("\\.(zip|xlsx)$", url, ignore.case = TRUE)
  espera_xls <- grepl("\\.xls$", url, ignore.case = TRUE)
  if (isTRUE(cache)) {
    destino <- destino %||% ruta_cache(url)
    if (file.exists(destino)) {
      if ((!espera_zip || zip_completo(destino)) && (!espera_xls || es_xls(destino))) {
        if (!silencioso) {
          message("Usando la copia local de ", nombre_url(url), ".")
        }
        memoria_guardar(paste0("origen:", destino), nombre_url(url))
        return(invisible(destino))
      }
      unlink(destino)
    }
  }
  if (is.null(destino)) {
    extension <- tools::file_ext(sub("[?#].*$", "", url))
    destino <- tempfile("importinegi_", fileext = if (nzchar(extension)) paste0(".", extension) else "")
  }
  carpeta <- dirname(destino)
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(carpeta)) {
    detener(
      "No se pudo crear la carpeta ", carpeta, ", donde se guardar\u00eda la descarga.",
      if (isTRUE(cache)) " Revisa la opci\u00f3n `importinegi.cache_dir`."
    )
  }
  parcial <- ruta_parcial(destino)
  on.exit(unlink(parcial), add = TRUE)
  if (!silencioso) {
    message(
      "Descargando ", nombre_url(url),
      if (!is.null(tamano) && !is.na(tamano)) paste0(" (", tamano, ")"),
      " ..."
    )
  }
  solicitud <- inegi_solicitud(url)
  if (!silencioso && interactive()) {
    solicitud <- httr2::req_progress(solicitud)
  }
  intentos <- inegi_opcion("importinegi.intentos", 3, 1, entero = TRUE)
  espera <- inegi_opcion("importinegi.espera", 2, 0)
  cortado <- FALSE
  for (vuelta in seq_len(intentos)) {
    respuesta <- inegi_ejecutar(solicitud, destino = parcial)
    estado <- httr2::resp_status(respuesta)
    cortado <- estado < 400 && espera_zip && es_zip(parcial) && !zip_completo(parcial)
    if (!cortado) {
      break
    }
    unlink(parcial)
    if (vuelta < intentos) {
      message("La descarga de ", nombre_url(url), " qued\u00f3 incompleta. Intento ", vuelta + 1, " de ", intentos, " ...")
      Sys.sleep(espera * vuelta)
    }
  }
  if (cortado) {
    detener(
      "La descarga de ", nombre_url(url), " qued\u00f3 incompleta: al archivo recibido le falta el final. ",
      "Intenta de nuevo m\u00e1s tarde."
    )
  }
  ajeno <- (espera_zip && !es_zip(parcial)) || (espera_xls && !es_xls(parcial))
  if (estado == 404 || (estado < 400 && ajeno)) {
    detener_no_publicado(url)
  }
  if (estado >= 400) {
    detener("El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " al solicitar ", url, ".")
  }
  unlink(destino)
  if (!file.rename(parcial, destino)) {
    file.copy(parcial, destino, overwrite = TRUE)
  }
  memoria_guardar(paste0("origen:", destino), nombre_url(url))
  invisible(destino)
}

# Descarga el contenido de una pagina o de un servicio del INEGI como texto.
inegi_texto <- function(url) {
  url <- inegi_url(url)
  respuesta <- inegi_ejecutar(inegi_solicitud(url))
  estado <- httr2::resp_status(respuesta)
  if (estado >= 400) {
    detener("El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " al solicitar ", url, ".")
  }
  httr2::resp_body_string(respuesta, encoding = "UTF-8")
}
