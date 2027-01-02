# Utilidades internas: indice de archivos zip, locales y remotos ---------------
#
# Un zip termina con un indice (el "directorio central") que lista sus archivos:
# nombre, metodo de compresion, tamano y posicion dentro del zip. Leerlo
# directamente sirve para tres cosas que utils::unzip() no resuelve:
#
#   * conocer el contenido de un zip sin que importe la codificacion de los
#     nombres de sus archivos (algunos zip del INEGI no usan UTF-8);
#   * avisar con claridad cuando un archivo usa un metodo de compresion que R
#     no puede abrir (unzip() solo dice "zip file is corrupt");
#   * descargar una sola parte de un zip remoto. Varios productos del INEGI son
#     un zip de 2 a 3 GB que contiene un zip por entidad: con el indice se
#     sabe en que bytes esta cada uno y se pide solo ese tramo. Casi todos los
#     guardan sin comprimir; el Marco Geoestadistico 2026 los comprime, y el
#     tramo se descomprime despues de descargarlo.
#     Tambien sirve con los archivos comprimidos: los productos de la Red
#     Nacional de Caminos son un zip de 150 a 690 MB con todas sus capas, y de
#     cada capa se descargan solo sus archivos (ver "Fuentes", al final).

# Bytes del final de un zip que se leen para buscar su indice. El registro que
# cierra un zip mide 22 bytes mas un comentario de hasta 65 535; en los zip del
# INEGI, el indice completo suele caber tambien en ese tramo. Es una funcion
# para poder sustituirla en las pruebas.
zip_tamano_cola <- function() {
  66000
}

# Numero entero sin signo guardado con el byte menos significativo primero.
zip_numero <- function(bytes) {
  sum(as.numeric(bytes) * 256^(seq_along(bytes) - 1))
}

# Campo de `n` bytes que empieza `desplazamiento` bytes despues de la posicion
# `inicio` (la del primer byte del registro, contando desde 1).
zip_campo <- function(bytes, inicio, desplazamiento, n) {
  zip_numero(bytes[(inicio + desplazamiento):(inicio + desplazamiento + n - 1)])
}

zip_firma <- function(bytes, inicio, firma) {
  inicio >= 1 && inicio + 3 <= length(bytes) &&
    identical(bytes[inicio:(inicio + 3)], as.raw(firma))
}

# Nombre del metodo de compresion de un archivo del zip, para los mensajes.
zip_metodo <- function(metodo) {
  nombres <- c("0" = "sin comprimir", "8" = "Deflate", "9" = "Deflate64", "12" = "BZIP2", "14" = "LZMA")
  nombre <- nombres[as.character(metodo)]
  ifelse(is.na(nombre), paste("m\u00e9todo", metodo), nombre)
}

# Interpreta el indice de un zip. `cola` son los ultimos bytes del archivo,
# `tamano` es el tamano total del archivo y `leer(desde, cuantos)` devuelve
# `cuantos` bytes a partir de la posicion `desde` (contando desde 0), para
# cuando el indice no cabe en la cola.
#
# Devuelve una tabla con una fila por archivo: `nombre` (con "/" como separador
# de carpetas y "_" en lugar de cada byte que no es ASCII), `original` (el
# nombre tal como esta en el zip, o NA si no es ASCII), `metodo`, `comprimido`,
# `tamano`, `posicion` (la de su encabezado dentro del zip, desde 0), `crc` (la
# suma de comprobacion CRC-32 de su contenido) y `fin` (la posicion donde
# empieza lo que sigue al archivo en el zip: el encabezado del siguiente o el
# indice).
zip_indice_interpretar <- function(cola, tamano, leer) {
  inicio_cola <- tamano - length(cola)
  fin <- NA
  candidatos <- which(cola == as.raw(0x50))
  for (candidato in rev(candidatos[candidatos <= length(cola) - 21])) {
    if (zip_firma(cola, candidato, c(0x50, 0x4b, 0x05, 0x06))) {
      fin <- candidato
      break
    }
  }
  if (is.na(fin)) {
    detener("El archivo no es un zip v\u00e1lido: no se encontr\u00f3 su \u00edndice.")
  }
  tamano_indice <- zip_campo(cola, fin, 12, 4)
  posicion_indice <- zip_campo(cola, fin, 16, 4)
  if (zip_campo(cola, fin, 10, 2) == 65535 || tamano_indice == 4294967295 ||
      posicion_indice == 4294967295) {
    # Zip de mas de 4 GB o de mas de 65 535 archivos: los datos del indice
    # estan en un registro aparte.
    localizador <- fin - 20
    if (!zip_firma(cola, localizador, c(0x50, 0x4b, 0x06, 0x07))) {
      detener("El archivo no es un zip v\u00e1lido: su \u00edndice est\u00e1 incompleto.")
    }
    registro <- leer(zip_campo(cola, localizador, 8, 8), 56)
    tamano_indice <- zip_campo(registro, 1, 40, 8)
    posicion_indice <- zip_campo(registro, 1, 48, 8)
  }
  indice <- if (posicion_indice >= inicio_cola) {
    cola[(posicion_indice - inicio_cola + 1):(posicion_indice - inicio_cola + tamano_indice)]
  } else {
    leer(posicion_indice, tamano_indice)
  }

  filas <- list()
  inicio <- 1
  while (inicio + 45 <= length(indice) && zip_firma(indice, inicio, c(0x50, 0x4b, 0x01, 0x02))) {
    metodo <- zip_campo(indice, inicio, 10, 2)
    crc <- zip_campo(indice, inicio, 16, 4)
    comprimido <- zip_campo(indice, inicio, 20, 4)
    descomprimido <- zip_campo(indice, inicio, 24, 4)
    largo_nombre <- zip_campo(indice, inicio, 28, 2)
    largo_extra <- zip_campo(indice, inicio, 30, 2)
    largo_comentario <- zip_campo(indice, inicio, 32, 2)
    posicion <- zip_campo(indice, inicio, 42, 4)
    bytes <- indice[seq_len(largo_nombre) + inicio + 45]

    # Los tamanos y posiciones de 4 GB o mas van en un campo adicional.
    campo <- inicio + 46 + largo_nombre
    fin_extra <- campo + largo_extra
    while (campo + 4 <= fin_extra) {
      largo <- zip_campo(indice, campo, 2, 2)
      if (zip_campo(indice, campo, 0, 2) == 1) {
        valor <- campo + 4
        if (descomprimido == 4294967295) {
          descomprimido <- zip_campo(indice, valor, 0, 8)
          valor <- valor + 8
        }
        if (comprimido == 4294967295) {
          comprimido <- zip_campo(indice, valor, 0, 8)
          valor <- valor + 8
        }
        if (posicion == 4294967295) {
          posicion <- zip_campo(indice, valor, 0, 8)
        }
      }
      campo <- campo + 4 + largo
    }

    ascii <- all(bytes < as.raw(0x80))
    legible <- bytes
    legible[legible >= as.raw(0x80)] <- as.raw(0x5f)
    legible[legible == as.raw(0x5c)] <- as.raw(0x2f)
    filas[[length(filas) + 1]] <- data.frame(
      nombre = rawToChar(legible),
      original = if (ascii) rawToChar(bytes) else NA_character_,
      metodo = metodo,
      comprimido = comprimido,
      tamano = descomprimido,
      posicion = posicion,
      crc = crc,
      stringsAsFactors = FALSE
    )
    inicio <- inicio + 46 + largo_nombre + largo_extra + largo_comentario
  }
  if (length(filas) == 0) {
    return(data.frame(
      nombre = character(), original = character(), metodo = numeric(), comprimido = numeric(),
      tamano = numeric(), posicion = numeric(), crc = numeric(), fin = numeric(), stringsAsFactors = FALSE
    ))
  }
  tabla <- do.call(rbind, filas)
  # Cada archivo ocupa desde su encabezado hasta el del siguiente; el ultimo,
  # hasta el indice.
  orden <- order(tabla$posicion)
  tabla$fin <- NA_real_
  tabla$fin[orden] <- c(tabla$posicion[orden][-1], posicion_indice)
  tabla
}

# Indice de un zip guardado en disco.
zip_indice_local <- function(zip) {
  if (!es_zip(zip)) {
    detener("El archivo ", basename(zip), " no es un zip v\u00e1lido.")
  }
  tamano <- file.size(zip)
  conexion <- file(zip, open = "rb")
  on.exit(close(conexion), add = TRUE)
  leer <- function(desde, cuantos) {
    seek(conexion, where = desde, origin = "start")
    readBin(conexion, what = "raw", n = cuantos)
  }
  cuantos <- min(tamano, zip_tamano_cola())
  zip_indice_interpretar(leer(tamano - cuantos, cuantos), tamano, leer)
}

# Dice si un zip guardado en disco esta completo. Una descarga cortada empieza
# como un zip ("PK") y no tiene su final: el registro que cierra el indice, con
# el indice justo donde ese registro dice. No descomprime nada: lee el final
# del archivo. La posicion declarada del indice debe ser la real, lo que
# descarta que el registro hallado sea el de un zip guardado dentro de otro
# que quedo cortado.
zip_completo <- function(archivo) {
  if (!es_zip(archivo)) {
    return(FALSE)
  }
  tamano <- file.size(archivo)
  conexion <- file(archivo, open = "rb")
  on.exit(close(conexion), add = TRUE)
  leer <- function(desde, cuantos) {
    seek(conexion, where = desde, origin = "start")
    readBin(conexion, what = "raw", n = cuantos)
  }
  cuantos <- min(tamano, zip_tamano_cola())
  zip_final_valido(leer(tamano - cuantos, cuantos), tamano, leer)
}

# La comprobacion de zip_completo(), sobre el final de un archivo: `cola` son
# sus ultimos bytes; `tamano`, lo que mide el archivo, y `leer(desde, cuantos)`
# trae otro tramo. Esta aparte para poder aplicarla a un zip remoto (lo hace
# data-raw/censo_zip.R con los zip del registro).
zip_final_valido <- function(cola, tamano, leer) {
  inicio_cola <- tamano - length(cola)
  candidatos <- which(cola == as.raw(0x50))
  for (fin in rev(candidatos[candidatos <= length(cola) - 21])) {
    if (!zip_firma(cola, fin, c(0x50, 0x4b, 0x05, 0x06))) {
      next
    }
    tamano_indice <- zip_campo(cola, fin, 12, 4)
    posicion_indice <- zip_campo(cola, fin, 16, 4)
    limite <- inicio_cola + fin - 1
    if (zip_campo(cola, fin, 10, 2) == 65535 || tamano_indice == 4294967295 || posicion_indice == 4294967295) {
      # Zip de mas de 4 GB o de mas de 65 535 archivos
      localizador <- fin - 20
      if (localizador < 1 || !zip_firma(cola, localizador, c(0x50, 0x4b, 0x06, 0x07))) {
        next
      }
      limite <- zip_campo(cola, localizador, 8, 8)
      if (limite + 56 > tamano) {
        next
      }
      registro <- leer(limite, 56)
      if (length(registro) < 56 || !zip_firma(registro, 1, c(0x50, 0x4b, 0x06, 0x06))) {
        next
      }
      tamano_indice <- zip_campo(registro, 1, 40, 8)
      posicion_indice <- zip_campo(registro, 1, 48, 8)
    }
    if (posicion_indice + tamano_indice > limite) {
      next
    }
    if (tamano_indice == 0) {
      return(TRUE)
    }
    primero <- leer(posicion_indice, 4)
    if (length(primero) == 4 && zip_firma(primero, 1, c(0x50, 0x4b, 0x01, 0x02))) {
      return(TRUE)
    }
  }
  FALSE
}

# Se detiene si alguno de los archivos del zip usa un metodo de compresion que
# utils::unzip() no puede abrir (solo abre los metodos 0 y 8). El error es de
# la clase "importinegi_metodo_zip". `zip` es el nombre del archivo para el
# mensaje y `consejo`, una frase que se agrega al final.
zip_exigir_metodos <- function(indice, zip, consejo = "") {
  ajenos <- indice[!indice$metodo %in% c(0, 8), ]
  if (nrow(ajenos) > 0) {
    stop(structure(
      class = c("importinegi_metodo_zip", "error", "condition"),
      list(
        message = paste0(
          "R no puede descomprimir ", enumerar(basename(ajenos$nombre), maximo = 6), " de ", basename(zip),
          ": el INEGI lo comprimi\u00f3 con ", zip_metodo(ajenos$metodo[1]), ", un m\u00e9todo que ",
          "utils::unzip() no maneja.", if (nzchar(consejo)) paste0(" ", consejo)
        ),
        call = NULL
      )
    ))
  }
  invisible(TRUE)
}

# Consejo para las capas: se pueden leer con sf despues de descomprimirlas con
# otro programa.
zip_consejo_capa <- function() {
  "Puedes descomprimir el archivo con otro programa y leerlo con sf::st_read()."
}

# Revisa un zip antes de extraerlo con utils::unzip(): que ninguna ruta salga
# de la carpeta de destino ("..", rutas absolutas) y que lo que se va a extraer
# (`archivos`, o todo) use un metodo de compresion que R abre. Si el indice no
# se puede leer, no se detiene: lo dira la descompresion.
zip_revisar <- function(zip, archivos = NULL) {
  indice <- tryCatch(zip_indice_local(zip), error = function(e) NULL)
  if (is.null(indice) || nrow(indice) == 0) {
    return(invisible(TRUE))
  }
  rutas <- gsub("\\", "/", ifelse(is.na(indice$nombre), "", indice$nombre), fixed = TRUE)
  fuera <- grepl("(^|/)[.][.](/|$)", rutas) | grepl("^(/|[A-Za-z]:)", rutas)
  if (any(fuera)) {
    detener(
      "El archivo ", nombre_inegi(zip), " no se descomprime: contiene rutas que salen de la carpeta de destino (",
      enumerar(indice$nombre[fuera], maximo = 3), "). Puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  if (!is.null(archivos)) {
    indice <- indice[indice$original %in% archivos | indice$nombre %in% archivos, , drop = FALSE]
  }
  zip_exigir_metodos(indice, nombre_inegi(zip))
}

# Zip remotos ---------------------------------------------------------------------

# Posicion en bytes como texto, sin notacion cientifica.
zip_posicion <- function(valor) {
  sprintf("%.0f", valor)
}

# Pide al servidor un tramo de un archivo (cabecera Range). `rango` es el texto
# que sigue a "bytes=": "0-99", o "-66000" para los ultimos 66 000 bytes.
#
# Si el servidor no atiende la solicitud parcial, enviaria el archivo completo
# (hasta 2.9 GB): con `maxfilesize_large`, curl corta la transferencia en
# cuanto la respuesta declara mas bytes que los pedidos. En ese caso, y cuando
# el servidor responde 200 con un archivo pequeño, el error es de la clase
# "importinegi_sin_parcial": quien pidio el tramo decide si descarga el archivo
# completo (regla D-7).
zip_remoto_solicitar <- function(url, rango, destino = NULL, progreso = FALSE) {
  solicitud <- zip_solicitud_parcial(url, rango)
  if (progreso && interactive()) {
    solicitud <- httr2::req_progress(solicitud)
  }
  respuesta <- inegi_ejecutar(solicitud, destino = destino)
  estado <- httr2::resp_status(respuesta)
  if (estado != 206) {
    mensaje <- paste0(
      "El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " a la descarga parcial de ", url, ". ",
      "Es posible que el archivo ya no exista o que el servidor haya dejado de aceptar descargas ",
      "parciales; en ese caso har\u00eda falta descargar el archivo completo. Puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
    if (estado == 200) {
      # Con codigo 200 llego un archivo completo y pequeño. Si no empieza como
      # un zip, es la pagina de "no encontrado" del INEGI: el archivo no existe
      inicio <- if (is.null(destino)) httr2::resp_body_raw(respuesta) else readBin(destino, what = "raw", n = 2)
      if (length(inicio) < 2 || !identical(inicio[1:2], as.raw(c(0x50, 0x4b)))) {
        detener_no_publicado(url)
      }
      stop(structure(
        class = c("importinegi_sin_parcial", "error", "condition"),
        list(message = mensaje, call = NULL)
      ))
    }
    if (estado == 404) {
      stop(structure(
        class = c("importinegi_no_publicado", "error", "condition"),
        list(message = mensaje, call = NULL)
      ))
    }
    detener(mensaje)
  }
  respuesta
}

# Lee en la memoria `cuantos` bytes de un archivo remoto a partir de `desde` y
# comprueba que lleguen todos.
zip_remoto_bytes <- function(url, desde, cuantos) {
  tramo <- paste0(zip_posicion(desde), "-", zip_posicion(desde + cuantos - 1))
  bytes <- httr2::resp_body_raw(zip_remoto_solicitar(url, tramo))
  if (length(bytes) != cuantos) {
    detener("La descarga de una parte de ", nombre_url(url), " qued\u00f3 incompleta. Intenta de nuevo.")
  }
  bytes
}

# Solicitud de un tramo de un archivo, con el limite de tamaño que corta la
# transferencia si el servidor envia mas que lo pedido.
zip_solicitud_parcial <- function(url, rango) {
  solicitud <- httr2::req_headers(inegi_solicitud(url), Range = paste0("bytes=", rango))
  httr2::req_options(solicitud, maxfilesize_large = zip_largo_rango(rango))
}

# Bytes que pide un rango: "0-99" son 100 y "-66000", los ultimos 66 000.
zip_largo_rango <- function(rango) {
  partes <- as.numeric(strsplit(sub("^-", "0-", rango), "-", fixed = TRUE)[[1]])
  if (startsWith(rango, "-")) partes[2] else partes[2] - partes[1] + 1
}

# Descarga completa de un producto cuyo servidor no acepto la descarga parcial
# (regla D-7): avisa antes, con el tamaño, y lo recibe en disco, en `completo`,
# donde se conserva durante la sesion de R.
zip_descargar_completo <- function(url, completo, tamano = NULL) {
  message(
    "El servidor del INEGI no acept\u00f3 la descarga parcial de ", nombre_url(url),
    ": se descarga el archivo completo",
    if (!is.null(tamano) && !is.na(tamano)) paste0(" (", tamano, ")"),
    ", que se conserva durante esta sesi\u00f3n de R."
  )
  inegi_descargar(url, destino = completo, tamano = tamano, cache = FALSE)
}

# Copia a `destino` uno de los archivos de un zip que ya esta en disco
# (`entrada` es su fila en el indice). Es lo que hace zip_remoto_entrada()
# cuando el producto se tuvo que descargar completo.
zip_local_entrada <- function(zip, entrada, destino) {
  if (entrada$metodo != 0) {
    return(zip_entrada_comprimida(zip_fuente_local(zip), entrada, destino))
  }
  inicio <- zip_fuente_datos(zip_fuente_local(zip), entrada)
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  parcial <- ruta_parcial(destino)
  on.exit(unlink(parcial), add = TRUE)
  origen <- file(zip, open = "rb")
  on.exit(close(origen), add = TRUE, after = FALSE)
  salida <- file(parcial, open = "wb")
  seek(origen, where = inicio, origin = "start")
  copiado <- zip_copiar_bytes(origen, salida, entrada$comprimido)
  close(salida)
  if (!copiado || file.size(parcial) != entrada$comprimido) {
    detener("No se pudo copiar ", basename(entrada$nombre), " de ", nombre_inegi(zip), ": el archivo est\u00e1 incompleto.")
  }
  unlink(destino)
  if (!file.rename(parcial, destino)) {
    file.copy(parcial, destino, overwrite = TRUE)
  }
  invisible(destino)
}

# Indice de un zip remoto. Solo descarga el final del archivo. Se guarda en la
# memoria de la sesion, para no pedirlo en cada llamada.
zip_remoto_indice <- function(url) {
  url <- inegi_url(url)
  clave <- paste0("zip_indice:", url)
  guardado <- memoria_obtener(clave)
  if (!is.null(guardado)) {
    return(guardado)
  }
  respuesta <- zip_remoto_solicitar(url, paste0("-", zip_posicion(zip_tamano_cola())))
  cola <- httr2::resp_body_raw(respuesta)
  rango <- httr2::resp_header(respuesta, "Content-Range")
  tamano <- suppressWarnings(as.numeric(sub("^.*/", "", if (is.null(rango)) "" else rango)))
  if (is.na(tamano)) {
    detener("El INEGI no indic\u00f3 el tama\u00f1o de ", url, "; no se puede leer su \u00edndice.")
  }
  leer <- function(desde, cuantos) zip_remoto_bytes(url, desde, cuantos)
  memoria_guardar(clave, zip_indice_interpretar(cola, tamano, leer))
}

# Descarga uno de los archivos de un zip remoto. `entrada` es su fila en el
# indice. Devuelve la ruta local. Del zip se pide solo el tramo que ocupa el
# archivo; si esta comprimido, se descomprime despues de descargarlo.
zip_remoto_entrada <- function(url, entrada, destino, silencioso = FALSE) {
  url <- inegi_url(url)
  if (entrada$metodo != 0) {
    zip_exigir_metodos(entrada, nombre_url(url))
    if (!silencioso) {
      message(
        "Descargando ", basename(entrada$nombre), " (", tamano_texto(entrada$comprimido),
        "; es una parte de ", nombre_url(url), ") ..."
      )
    }
    fuente <- list(tipo = "remota", nombre = nombre_url(url), url = url)
    return(zip_entrada_comprimida(fuente, entrada, destino, progreso = !silencioso))
  }
  encabezado <- httr2::resp_body_raw(zip_remoto_solicitar(
    url, paste0(zip_posicion(entrada$posicion), "-", zip_posicion(entrada$posicion + 29))
  ))
  if (!zip_firma(encabezado, 1, c(0x50, 0x4b, 0x03, 0x04))) {
    detener("El \u00edndice de ", nombre_url(url), " no corresponde a su contenido.")
  }
  inicio <- entrada$posicion + 30 + zip_campo(encabezado, 1, 26, 2) + zip_campo(encabezado, 1, 28, 2)

  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  parcial <- ruta_parcial(destino)
  on.exit(unlink(parcial), add = TRUE)
  if (!silencioso) {
    message(
      "Descargando ", basename(entrada$nombre), " (", tamano_texto(entrada$comprimido),
      "; es una parte de ", nombre_url(url), ") ..."
    )
  }
  zip_remoto_solicitar(
    url, paste0(zip_posicion(inicio), "-", zip_posicion(inicio + entrada$comprimido - 1)),
    destino = parcial, progreso = !silencioso
  )
  if (!file.exists(parcial) || file.size(parcial) != entrada$comprimido) {
    detener("La descarga de ", basename(entrada$nombre), " qued\u00f3 incompleta. Intenta de nuevo.")
  }
  unlink(destino)
  if (!file.rename(parcial, destino)) {
    file.copy(parcial, destino, overwrite = TRUE)
  }
  invisible(destino)
}

# Fuentes --------------------------------------------------------------------------
#
# Una "fuente" es un zip del que se leen tramos: un archivo remoto, que se lee
# con solicitudes parciales, o un archivo local. Con una fuente se obtiene el
# indice del zip (o el de un zip guardado sin comprimir dentro de el) y se
# descargan solo algunos de sus archivos, esten o no comprimidos.
#
# Los archivos descargados no se pueden abrir sueltos: un archivo comprimido con
# Deflate no trae encabezado ni suma de comprobacion. Por eso se "empacan" en un
# zip nuevo, pequeño, con los nombres que se indiquen: se copian sus datos tal
# como estan, sin descomprimirlos, y se escribe un indice nuevo con los
# tamaños y las sumas de comprobacion del indice original. Ese zip lo abre
# utils::unzip(). Como utils::unzip() no revisa las sumas de comprobacion, lo
# que protege de una descarga incompleta es que cada tramo recibido mida lo
# pedido y que cada archivo, al extraerlo, mida lo que dice el indice (ver
# zip_extraer_completo()).

# Bytes de un numero entero sin signo, con el byte menos significativo primero.
zip_bytes <- function(valor, n) {
  as.raw((valor %/% 256^(seq_len(n) - 1)) %% 256)
}

# Copia `cuantos` bytes de una conexion a otra, por bloques.
zip_copiar_bytes <- function(origen, salida, cuantos) {
  while (cuantos > 0) {
    bloque <- readBin(origen, what = "raw", n = min(cuantos, 8 * 1024^2))
    if (length(bloque) == 0) {
      return(FALSE)
    }
    writeBin(bloque, salida)
    cuantos <- cuantos - length(bloque)
  }
  TRUE
}

# Extrae en `carpeta` todos los archivos de un zip y comprueba que cada uno
# mida lo que dice el indice del zip. utils::unzip() avisa cuando los datos
# comprimidos estan truncados, pero no revisa las sumas de comprobacion.
zip_extraer_completo <- function(zip, carpeta) {
  extraer_zip(zip, carpeta)
  indice <- zip_indice_local(zip)
  indice <- indice[!grepl("/$", indice$nombre), ]
  medidos <- file.size(file.path(carpeta, indice$nombre))
  if (anyNA(medidos) || any(medidos != indice$tamano)) {
    detener("No se pudo descomprimir ", basename(zip), ": su contenido no mide lo que indica su \u00edndice.")
  }
  invisible(carpeta)
}

# Copia a `destino` un archivo que esta comprimido dentro de un zip (`fuente`,
# local o remota; `entrada` es su fila en el indice): sus datos se empacan en
# un zip de un solo archivo, que se descomprime con utils::unzip(). De una
# fuente remota se descarga solo el tramo que ocupa el archivo.
zip_entrada_comprimida <- function(fuente, entrada, destino, progreso = FALSE) {
  zip_exigir_metodos(entrada, fuente$nombre)
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  carpeta <- tempfile("importinegi_", tmpdir = dirname(destino))
  dir.create(carpeta, recursive = TRUE)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  paquete <- file.path(carpeta, "paquete.zip")
  zip_fuente_empacar(fuente, entrada, "entrada", paquete, progreso = progreso)
  extraido <- tryCatch(zip_extraer_completo(paquete, carpeta), error = function(e) e)
  unlink(paquete)
  if (inherits(extraido, "error")) {
    if (identical(fuente$tipo, "local")) {
      detener(
        "No se pudo copiar ", basename(entrada$nombre), " de ", nombre_inegi(fuente$ruta),
        ": el archivo est\u00e1 incompleto."
      )
    }
    detener("La descarga de ", basename(entrada$nombre), " qued\u00f3 incompleta. Intenta de nuevo.")
  }
  extraido <- file.path(carpeta, "entrada")
  unlink(destino)
  if (!file.rename(extraido, destino)) {
    file.copy(extraido, destino, overwrite = TRUE)
  }
  invisible(destino)
}

# Fuente de un zip guardado en disco.
zip_fuente_local <- function(archivo) {
  if (!es_zip(archivo)) {
    detener("El archivo ", basename(archivo), " no es un zip v\u00e1lido.")
  }
  list(tipo = "local", nombre = basename(archivo), ruta = archivo, tamano = file.size(archivo))
}

# Fuente de un zip remoto. Pide al servidor el final del archivo, donde esta su
# indice, y lo conserva.
#
# Si el servidor no atiende la solicitud parcial y envia el archivo completo
# (codigo 200), el archivo no se pierde: queda en `completo` y la fuente es ese
# archivo local, con `completa = TRUE`. La respuesta se recibe en disco, no en
# la memoria, por si es el archivo entero.
#
# La fuente remota se guarda en la memoria de la sesion.
#
# Si el archivo mide mas que el tramo pedido, curl corta la transferencia antes
# de recibirlo (ver zip_remoto_solicitar()): entonces se avisa, con el tamaño
# (`tamano`, un texto), y se descarga completo al disco (regla D-7); la fuente
# lleva `avisado = TRUE`. Con permitir_completo = FALSE no se descarga: es un error.
# Es para los zip de Topografia, que pesan 13 GB.
zip_fuente_remota <- function(url, completo, tamano = NULL, permitir_completo = TRUE) {
  url <- inegi_url(url)
  clave <- paste0("zip_fuente:", url)
  guardada <- memoria_obtener(clave)
  if (!is.null(guardada)) {
    return(guardada)
  }
  dir.create(dirname(completo), recursive = TRUE, showWarnings = FALSE)
  recibido <- ruta_parcial(completo)
  on.exit(unlink(recibido), add = TRUE)
  solicitud <- zip_solicitud_parcial(url, paste0("-", zip_posicion(zip_tamano_cola())))
  respuesta <- tryCatch(
    inegi_ejecutar(solicitud, destino = recibido),
    importinegi_sin_parcial = function(e) NULL
  )
  if (is.null(respuesta)) {
    if (!permitir_completo) {
      detener(
        "El servidor del INEGI no acept\u00f3 la descarga parcial de ", nombre_url(url), ", y el archivo completo",
        if (!is.null(tamano) && !is.na(tamano)) paste0(", que pesa ", tamano, ","), " no se descarga. Intenta m\u00e1s ",
        "tarde."
      )
    }
    zip_descargar_completo(url, completo, tamano)
    fuente <- zip_fuente_local(completo)
    fuente$completa <- TRUE
    fuente$avisado <- TRUE
    return(fuente)
  }
  estado <- httr2::resp_status(respuesta)
  if (estado == 206) {
    rango <- httr2::resp_header(respuesta, "Content-Range")
    tamano <- suppressWarnings(as.numeric(sub("^.*/", "", if (is.null(rango)) "" else rango)))
    if (is.na(tamano)) {
      detener("El INEGI no indic\u00f3 el tama\u00f1o de ", url, "; no se puede leer su \u00edndice.")
    }
    fuente <- list(
      tipo = "remota", nombre = nombre_url(url), url = url, tamano = tamano,
      cola = readBin(recibido, what = "raw", n = file.size(recibido))
    )
    return(memoria_guardar(clave, fuente))
  }
  if (estado == 404 || (estado < 400 && !es_zip(recibido))) {
    detener_no_publicado(url)
  }
  if (estado >= 400) {
    detener("El INEGI respondi\u00f3 con el c\u00f3digo ", estado, " al solicitar ", url, ".")
  }
  # El servidor envio el archivo completo
  unlink(completo)
  if (!file.rename(recibido, completo)) {
    file.copy(recibido, completo, overwrite = TRUE)
  }
  fuente <- zip_fuente_local(completo)
  fuente$completa <- TRUE
  fuente
}

# Lee en la memoria `cuantos` bytes de la fuente a partir de la posicion `desde`
# (contando desde 0).
zip_fuente_leer <- function(fuente, desde, cuantos) {
  if (cuantos <= 0) {
    return(raw())
  }
  if (identical(fuente$tipo, "local")) {
    conexion <- file(fuente$ruta, open = "rb")
    on.exit(close(conexion), add = TRUE)
    seek(conexion, where = desde, origin = "start")
    return(readBin(conexion, what = "raw", n = cuantos))
  }
  # El final del archivo ya se tiene
  inicio_cola <- fuente$tamano - length(fuente$cola)
  if (desde >= inicio_cola && desde + cuantos <= fuente$tamano) {
    return(fuente$cola[desde - inicio_cola + seq_len(cuantos)])
  }
  zip_remoto_bytes(fuente$url, desde, cuantos)
}

# Indice del zip que ocupa `largo` bytes de la fuente a partir de `inicio`: toda
# la fuente o un zip guardado sin comprimir dentro de ella. Las posiciones del
# indice son posiciones en la fuente. El final de un zip guardado dentro de otro
# suele estar en el tramo que ya se tiene del producto: se busca primero ahi, para
# no pedirlo otra vez.
zip_fuente_indice <- function(fuente, inicio = 0, largo = fuente$tamano) {
  clave <- paste0("zip_indice:", fuente$url %||% fuente$ruta, ":", zip_posicion(inicio))
  guardado <- if (identical(fuente$tipo, "remota")) memoria_obtener(clave)
  if (!is.null(guardado)) {
    return(guardado)
  }
  leer <- function(desde, n) zip_fuente_leer(fuente, inicio + desde, n)
  interpretar <- function(cuantos) zip_indice_interpretar(leer(largo - cuantos, cuantos), largo, leer)
  cuantos <- min(largo, zip_tamano_cola())
  en_cola <- inicio + largo - (fuente$tamano - length(fuente$cola))
  indice <- if (en_cola >= 1024 && en_cola < cuantos) {
    tryCatch(interpretar(en_cola), error = function(e) NULL)
  }
  indice <- indice %||% interpretar(cuantos)
  indice$posicion <- indice$posicion + inicio
  indice$fin <- indice$fin + inicio
  if (identical(fuente$tipo, "remota")) {
    memoria_guardar(clave, indice)
  }
  indice
}

# Posicion en la fuente donde empiezan los datos de un archivo del zip (`entrada`
# es su fila en el indice): despues de su encabezado, que mide 30 bytes mas el
# nombre y un campo adicional de largo variable.
zip_fuente_datos <- function(fuente, entrada) {
  clave <- paste0("zip_datos:", fuente$url %||% fuente$ruta, ":", zip_posicion(entrada$posicion))
  guardada <- if (identical(fuente$tipo, "remota")) memoria_obtener(clave)
  if (!is.null(guardada)) {
    return(guardada)
  }
  encabezado <- zip_fuente_leer(fuente, entrada$posicion, 30)
  if (length(encabezado) < 30 || !zip_firma(encabezado, 1, c(0x50, 0x4b, 0x03, 0x04))) {
    detener("El \u00edndice de ", fuente$nombre, " no corresponde a su contenido.")
  }
  datos <- entrada$posicion + 30 + zip_campo(encabezado, 1, 26, 2) + zip_campo(encabezado, 1, 28, 2)
  if (identical(fuente$tipo, "remota")) {
    memoria_guardar(clave, datos)
  }
  datos
}

# Empaca en `destino` (un zip nuevo) los archivos de la fuente indicados en
# `entradas` (filas de su indice), con los nombres de `nombres`. De una fuente
# remota descarga solo esos archivos: una solicitud parcial por cada grupo de
# archivos contiguos, que se recibe en disco.
zip_fuente_empacar <- function(fuente, entradas, nombres, destino, progreso = FALSE) {
  zip_exigir_metodos(entradas, fuente$nombre, zip_consejo_capa())
  limite <- 4294967295
  if (any(entradas$comprimido >= limite | entradas$tamano >= limite) ||
      sum(entradas$comprimido) + 200 * nrow(entradas) >= limite) {
    detener(
      "Los archivos de ", fuente$nombre, " que se piden pesan 4 GB o m\u00e1s y no se pueden descargar por separado."
    )
  }
  orden <- order(entradas$posicion)
  entradas <- entradas[orden, ]
  nombres <- nombres[orden]
  grupos <- cumsum(c(TRUE, entradas$posicion[-1] != entradas$fin[-nrow(entradas)]))

  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  parcial <- ruta_parcial(destino)
  on.exit(unlink(parcial), add = TRUE)
  salida <- file(parcial, open = "wb")
  abierta <- TRUE
  on.exit(if (abierta) close(salida), add = TRUE)

  indice <- raw()
  escritos <- 0
  for (grupo in unique(grupos)) {
    filas <- which(grupos == grupo)
    inicio <- entradas$posicion[filas[1]]
    largo <- entradas$fin[filas[length(filas)]] - inicio
    registros <- zip_empacar_tramo(fuente, entradas[filas, ], nombres[filas], inicio, largo, salida, escritos, progreso)
    indice <- c(indice, registros)
    escritos <- escritos + sum(30 + nchar(nombres[filas], type = "bytes") + entradas$comprimido[filas])
  }
  writeBin(
    c(
      indice, as.raw(c(0x50, 0x4b, 0x05, 0x06)), zip_bytes(0, 4),
      zip_bytes(nrow(entradas), 2), zip_bytes(nrow(entradas), 2),
      zip_bytes(length(indice), 4), zip_bytes(escritos, 4), zip_bytes(0, 2)
    ),
    salida
  )
  close(salida)
  abierta <- FALSE
  unlink(destino)
  if (!file.rename(parcial, destino)) {
    file.copy(parcial, destino, overwrite = TRUE)
  }
  invisible(destino)
}

# Copia a `salida` los archivos de un tramo de la fuente (un grupo de archivos
# contiguos, que ocupa `largo` bytes a partir de `inicio`), cada uno con un
# encabezado nuevo, y devuelve sus registros para el indice del zip nuevo.
# `escritos` son los bytes que ya tiene `salida`.
zip_empacar_tramo <- function(fuente, entradas, nombres, inicio, largo, salida, escritos, progreso) {
  if (identical(fuente$tipo, "local")) {
    ruta <- fuente$ruta
    base <- 0
  } else {
    ruta <- tempfile("importinegi_", fileext = ".tramo")
    on.exit(unlink(ruta), add = TRUE)
    zip_remoto_solicitar(
      fuente$url, paste0(zip_posicion(inicio), "-", zip_posicion(inicio + largo - 1)),
      destino = ruta, progreso = progreso
    )
    if (!file.exists(ruta) || file.size(ruta) != largo) {
      detener("La descarga de una parte de ", fuente$nombre, " qued\u00f3 incompleta. Intenta de nuevo.")
    }
    base <- inicio
  }
  origen <- file(ruta, open = "rb")
  on.exit(close(origen), add = TRUE, after = FALSE)

  registros <- raw()
  for (i in seq_len(nrow(entradas))) {
    entrada <- entradas[i, ]
    seek(origen, where = entrada$posicion - base, origin = "start")
    encabezado <- readBin(origen, what = "raw", n = 30)
    if (length(encabezado) < 30 || !zip_firma(encabezado, 1, c(0x50, 0x4b, 0x03, 0x04))) {
      detener("El \u00edndice de ", fuente$nombre, " no corresponde a su contenido.")
    }
    datos <- entrada$posicion - base + 30 + zip_campo(encabezado, 1, 26, 2) + zip_campo(encabezado, 1, 28, 2)
    seek(origen, where = datos, origin = "start")
    nombre <- charToRaw(nombres[i])
    # Campos que comparten el encabezado y el registro del indice: version,
    # marcas, metodo, hora, fecha (1 de enero de 1980), suma de comprobacion,
    # tamaños y largo del nombre y del campo adicional
    comunes <- c(
      zip_bytes(20, 2), zip_bytes(0, 2), zip_bytes(entrada$metodo, 2), zip_bytes(0, 2), zip_bytes(33, 2),
      zip_bytes(entrada$crc, 4), zip_bytes(entrada$comprimido, 4), zip_bytes(entrada$tamano, 4),
      zip_bytes(length(nombre), 2), zip_bytes(0, 2)
    )
    writeBin(c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), comunes, nombre), salida)
    if (!zip_copiar_bytes(origen, salida, entrada$comprimido)) {
      detener("La descarga de una parte de ", fuente$nombre, " qued\u00f3 incompleta. Intenta de nuevo.")
    }
    registros <- c(
      registros, as.raw(c(0x50, 0x4b, 0x01, 0x02)), zip_bytes(20, 2), comunes,
      zip_bytes(0, 2), zip_bytes(0, 2), zip_bytes(0, 2), zip_bytes(0, 4), zip_bytes(escritos, 4), nombre
    )
    escritos <- escritos + 30 + length(nombre) + entrada$comprimido
  }
  registros
}
