# Censo de los zip del registro: lee el indice de cada zip (los ultimos bytes
# del archivo, sin descargarlo) y anota lo que cambia de un sistema operativo a
# otro o lo que R no puede abrir:
#
#   - nombres de archivo que no son ASCII, y si estan en UTF-8 o en una pagina
#     de codigos de DOS o de Windows;
#   - "\" como separador de carpetas;
#   - entradas que saldrian de la carpeta de extraccion ("..", rutas absolutas);
#   - metodos de compresion distintos de Deflate (el unico que abre R, ademas
#     de los archivos sin comprimir), archivos cifrados y estructuras zip64;
#   - zip dentro del zip;
#   - nombres que solo se distinguen por las mayusculas (en Windows y macOS uno
#     sustituye al otro), nombres que Windows no admite y el largo de la ruta
#     mas larga.
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/censo_zip.R [salida.csv] [cuantos]
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. Pide de
# cada zip sus ultimos 66 000 bytes y, si el indice no cabe ahi, el tramo que
# lo contiene. No cambia nada del paquete: escribe un CSV con una fila por zip
# y un resumen en la salida.

source(file.path("data-raw", "barrido_registro.R"))

censo_direcciones <- function() {
  registro <- ns("registro_archivos")
  todas <- rbind(
    data.frame(origen = registro$proyecto, edicion = as.character(registro$edicion),
               url = ns("registro_url")(registro), stringsAsFactors = FALSE),
    data.frame(origen = "marco geoestadistico", edicion = as.character(ns("mg_productos")$edicion),
               url = ns("inegi_url")(ns("mg_productos")$ruta), stringsAsFactors = FALSE),
    data.frame(origen = "red de caminos", edicion = as.character(ns("rnc_productos")$edicion),
               url = ns("inegi_url")(ns("rnc_productos")$ruta), stringsAsFactors = FALSE)
  )
  todas$url <- ns("inegi_url")(todas$url)
  todas <- todas[grepl("\\.zip$", todas$url, ignore.case = TRUE), ]
  todas[!duplicated(todas$url), ]
}

censo_cola <- 66000

censo_solicitud <- function(url, rango = paste0("-", censo_cola)) {
  solicitud <- httr2::req_headers(ns("inegi_solicitud")(url), Range = paste0("bytes=", rango))
  httr2::req_options(solicitud, timeout = 120, maxfilesize = 4 * 1024^2)
}

numero <- function(bytes) sum(as.numeric(bytes) * 256^(seq_along(bytes) - 1))
campo <- function(bytes, inicio, desplazamiento, n) numero(bytes[(inicio + desplazamiento):(inicio + desplazamiento + n - 1)])
firma <- function(bytes, inicio, esperada) {
  inicio >= 1 && inicio + 3 <= length(bytes) && identical(bytes[inicio:(inicio + 3)], as.raw(esperada))
}

# Interpreta el indice a partir de la cola del archivo. `leer(desde, cuantos)`
# trae otro tramo cuando el indice no cabe en la cola. Devuelve una tabla con
# una fila por entrada, o un texto con el motivo si no se pudo leer.
censo_indice <- function(cola, total, leer) {
  inicio_cola <- total - length(cola)
  fin <- NA
  candidatos <- which(cola == as.raw(0x50))
  for (candidato in rev(candidatos[candidatos <= length(cola) - 21])) {
    if (firma(cola, candidato, c(0x50, 0x4b, 0x05, 0x06))) {
      fin <- candidato
      break
    }
  }
  if (is.na(fin)) {
    return("no se encontro el indice")
  }
  zip64 <- FALSE
  tamano_indice <- campo(cola, fin, 12, 4)
  posicion_indice <- campo(cola, fin, 16, 4)
  if (campo(cola, fin, 10, 2) == 65535 || tamano_indice == 4294967295 || posicion_indice == 4294967295) {
    zip64 <- TRUE
    localizador <- fin - 20
    if (!firma(cola, localizador, c(0x50, 0x4b, 0x06, 0x07))) {
      return("indice zip64 incompleto")
    }
    registro <- leer(campo(cola, localizador, 8, 8), 56)
    tamano_indice <- campo(registro, 1, 40, 8)
    posicion_indice <- campo(registro, 1, 48, 8)
  } else if (firma(cola, fin - 20, c(0x50, 0x4b, 0x06, 0x07))) {
    zip64 <- TRUE
  }
  indice <- if (posicion_indice >= inicio_cola) {
    cola[(posicion_indice - inicio_cola + 1):(posicion_indice - inicio_cola + tamano_indice)]
  } else {
    leer(posicion_indice, tamano_indice)
  }
  filas <- list()
  inicio <- 1
  while (inicio + 45 <= length(indice) && firma(indice, inicio, c(0x50, 0x4b, 0x01, 0x02))) {
    largo_nombre <- campo(indice, inicio, 28, 2)
    largo_extra <- campo(indice, inicio, 30, 2)
    largo_comentario <- campo(indice, inicio, 32, 2)
    comprimido <- campo(indice, inicio, 20, 4)
    tamano <- campo(indice, inicio, 24, 4)
    posicion <- campo(indice, inicio, 42, 4)
    filas[[length(filas) + 1]] <- list(
      bytes = indice[seq_len(largo_nombre) + inicio + 45],
      sistema = campo(indice, inicio, 5, 1),
      banderas = campo(indice, inicio, 8, 2),
      metodo = campo(indice, inicio, 10, 2),
      comprimido = comprimido, tamano = tamano,
      zip64 = comprimido == 4294967295 || tamano == 4294967295 || posicion == 4294967295
    )
    inicio <- inicio + 46 + largo_nombre + largo_extra + largo_comentario
  }
  list(filas = filas, zip64 = zip64)
}

reservado_windows <- function(nombres) {
  partes <- strsplit(nombres, "/", fixed = TRUE)
  vapply(partes, function(p) {
    p <- p[nzchar(p)]
    base <- toupper(sub("[.].*$", "", p))
    any(grepl("[<>:\"|?*]", p)) || any(grepl("[ .]$", p)) ||
      any(base %in% c("CON", "PRN", "AUX", "NUL", paste0("COM", 1:9), paste0("LPT", 1:9)))
  }, logical(1))
}

# Resumen de un zip a partir de su indice.
censo_resumir <- function(indice) {
  vacio <- list(
    leido = FALSE, entradas = NA_integer_, no_ascii = NA_integer_, utf8_bandera = NA_integer_,
    utf8_sin_bandera = NA_integer_, otra_codificacion = NA_integer_, barra = NA_integer_, puntos = NA_integer_,
    absolutas = NA_integer_, metodos = NA_character_, otros_metodos = NA_integer_, cifrados = NA_integer_,
    zip64 = NA, anidados = NA_integer_, anidados_comprimidos = NA_integer_, colisiones = NA_integer_,
    reservados = NA_integer_, largo_maximo = NA_integer_, profundidad = NA_integer_, descomprimido = NA_real_,
    sistemas = NA_character_, ejemplo = NA_character_, nota = NA_character_
  )
  if (is.character(indice)) {
    vacio$nota <- indice
    return(vacio)
  }
  filas <- indice$filas
  if (length(filas) == 0) {
    vacio$leido <- TRUE
    vacio$entradas <- 0L
    return(vacio)
  }
  crudos <- lapply(filas, `[[`, "bytes")
  banderas <- vapply(filas, `[[`, numeric(1), "banderas")
  metodo <- vapply(filas, `[[`, numeric(1), "metodo")
  ascii <- vapply(crudos, function(b) all(b < as.raw(0x80)), logical(1))
  con_bandera <- bitwAnd(as.integer(banderas), 0x800L) != 0
  texto <- vapply(crudos, function(b) rawToChar(b[b != as.raw(0)]), character(1))
  valido <- validUTF8(texto)
  # Nombre legible: "/" como separador y "_" en cada byte que no es ASCII
  legible <- vapply(crudos, function(b) {
    b[b >= as.raw(0x80)] <- as.raw(0x5f)
    b[b == as.raw(0x5c)] <- as.raw(0x2f)
    rawToChar(b[b != as.raw(0)])
  }, character(1))
  es_carpeta <- grepl("/$", legible)
  archivos <- legible[!es_carpeta]
  partes <- strsplit(legible, "/", fixed = TRUE)
  raro <- which(!ascii)
  list(
    leido = TRUE,
    entradas = length(filas),
    no_ascii = sum(!ascii),
    utf8_bandera = sum(!ascii & con_bandera),
    utf8_sin_bandera = sum(!ascii & !con_bandera & valido),
    otra_codificacion = sum(!ascii & !con_bandera & !valido),
    barra = sum(vapply(crudos, function(b) any(b == as.raw(0x5c)), logical(1))),
    puntos = sum(vapply(partes, function(p) any(p == ".."), logical(1))),
    absolutas = sum(grepl("^/|^[A-Za-z]:", legible)),
    metodos = paste(names(table(metodo)), as.integer(table(metodo)), sep = ":", collapse = " "),
    otros_metodos = sum(!metodo %in% c(0, 8)),
    cifrados = sum(bitwAnd(as.integer(banderas), 1L) != 0),
    zip64 = isTRUE(indice$zip64) || any(vapply(filas, `[[`, logical(1), "zip64")),
    anidados = sum(grepl("[.]zip$", legible, ignore.case = TRUE)),
    anidados_comprimidos = sum(grepl("[.]zip$", legible, ignore.case = TRUE) & metodo != 0),
    colisiones = sum(duplicated(tolower(archivos))),
    reservados = sum(reservado_windows(legible)),
    largo_maximo = max(nchar(legible, type = "bytes")),
    profundidad = max(lengths(partes)),
    descomprimido = sum(Filter(function(v) v < 4294967295, vapply(filas, `[[`, numeric(1), "tamano"))),
    sistemas = paste(sort(unique(vapply(filas, `[[`, numeric(1), "sistema"))), collapse = ","),
    ejemplo = if (length(raro) > 0) paste(as.character(crudos[[raro[1]]]), collapse = "") else
      legible[which.max(nchar(legible, type = "bytes"))],
    nota = NA_character_
  )
}

censo_finales <- new.env()
censo_finales$revisados <- 0
censo_finales$rechazados <- 0

censo_leer <- function(url, respuesta) {
  if (inherits(respuesta, "httr2_http") && !is.null(respuesta$resp)) {
    respuesta <- respuesta$resp
  }
  if (inherits(respuesta, "error")) {
    return(censo_resumir(paste("sin respuesta:", gsub("\\s+", " ", conditionMessage(respuesta)))))
  }
  estado <- httr2::resp_status(respuesta)
  if (!estado %in% c(200, 206) || !httr2::resp_has_body(respuesta)) {
    return(censo_resumir(paste("codigo", estado)))
  }
  cola <- httr2::resp_body_raw(respuesta)
  rango <- httr2::resp_header(respuesta, "Content-Range")
  total <- if (!is.null(rango)) suppressWarnings(as.numeric(sub("^.*/", "", rango))) else length(cola)
  if (is.na(total)) {
    return(censo_resumir("sin tamano total"))
  }
  leer <- function(desde, cuantos) {
    tramo <- httr2::req_perform(censo_solicitud(url, sprintf("%.0f-%.0f", desde, desde + cuantos - 1)))
    httr2::resp_body_raw(tramo)
  }
  indice <- tryCatch(censo_indice(cola, total, leer), error = function(e) paste("error:", conditionMessage(e)))
  # La regla con que el paquete decide si un zip descargado esta completo
  # (zip_completo()) debe aceptar todos los zip del INEGI: se anota cada uno
  # que no la cumple.
  valido <- tryCatch(isTRUE(ns("zip_final_valido")(cola, total, leer)), error = function(e) NA)
  censo_finales$revisados <- censo_finales$revisados + 1
  if (!isTRUE(valido)) {
    censo_finales$rechazados <- censo_finales$rechazados + 1
    cat("@@|final|rechazado|", url, "|", total, "|", valido, "\n", sep = "")
  }
  resumen <- censo_resumir(indice)
  resumen$total <- total
  resumen
}

censar <- function(direcciones = censo_direcciones(), simultaneas = 6, pausa = 0.2, avisar = 500) {
  lotes <- split(seq_len(nrow(direcciones)), ceiling(seq_len(nrow(direcciones)) / simultaneas))
  filas <- vector("list", nrow(direcciones))
  for (lote in lotes) {
    respuestas <- httr2::req_perform_parallel(lapply(direcciones$url[lote], censo_solicitud), on_error = "continue")
    for (k in seq_along(lote)) {
      fila <- censo_leer(direcciones$url[lote[k]], respuestas[[k]])
      if (is.null(fila$total)) fila$total <- NA_real_
      filas[[lote[k]]] <- as.data.frame(fila, stringsAsFactors = FALSE)
    }
    if (max(lote) %/% avisar != (min(lote) - 1) %/% avisar) message("  ", max(lote), " de ", nrow(direcciones))
    Sys.sleep(pausa)
  }
  cbind(direcciones, do.call(rbind, filas))
}

resumir_censo <- function(censo) {
  leidos <- censo[censo$leido, ]
  cat("Zip del registro:", nrow(censo), "| indice leido:", nrow(leidos), "| sin leer:", nrow(censo) - nrow(leidos), "\n")
  if (nrow(leidos) < nrow(censo)) {
    print(utils::head(sort(table(censo$nota[!censo$leido]), decreasing = TRUE), 10))
  }
  cat("@@|final|resumen|revisados=", censo_finales$revisados, "|rechazados=", censo_finales$rechazados, "\n", sep = "")
  cat("Entradas en total:", format(sum(leidos$entradas), big.mark = ","),
      "| contenido descomprimido:", round(sum(leidos$descomprimido) / 1024^3, 1), "GB\n")
  medidas <- c("no_ascii", "utf8_bandera", "utf8_sin_bandera", "otra_codificacion", "barra", "puntos", "absolutas",
               "otros_metodos", "cifrados", "zip64", "anidados", "anidados_comprimidos", "colisiones", "reservados")
  cat("\nZip con cada rasgo, por origen (numero de zip):\n")
  tabla <- do.call(rbind, lapply(split(leidos, leidos$origen), function(grupo) {
    c(zip = nrow(grupo), vapply(medidas, function(m) sum(grupo[[m]] > 0, na.rm = TRUE), numeric(1)),
      largo_maximo = max(grupo$largo_maximo, na.rm = TRUE), profundidad = max(grupo$profundidad, na.rm = TRUE),
      entradas_maximo = max(grupo$entradas, na.rm = TRUE))
  }))
  tabla <- rbind(tabla, TOTAL = c(colSums(tabla[, c("zip", medidas), drop = FALSE]),
                                 apply(tabla[, c("largo_maximo", "profundidad", "entradas_maximo"), drop = FALSE], 2, max)))
  ancho <- getOption("width")
  options(width = 250)
  print(t(tabla))
  options(width = ancho)
  cat("\nMetodos de compresion (metodo:entradas, sumado):\n")
  pares <- unlist(strsplit(leidos$metodos, " ", fixed = TRUE))
  suma <- tapply(as.numeric(sub("^.*:", "", pares)), sub(":.*$", "", pares), sum)
  print(suma)
  cat("Sistema que creo las entradas (0 = DOS o Windows, 3 = Unix, 10 = NTFS, 19 = macOS):\n")
  print(sort(table(leidos$sistemas), decreasing = TRUE))
  mostrar <- function(titulo, cuales, maximo = 25) {
    filas <- leidos[cuales, ]
    if (nrow(filas) == 0) {
      return(invisible(NULL))
    }
    cat("\n", titulo, " (", nrow(filas), "):\n", sep = "")
    porcion <- utils::head(filas[order(filas$origen, filas$edicion), ], maximo)
    for (i in seq_len(nrow(porcion))) {
      cat(sprintf("  %-22s %-6s %s | entradas %d | metodos %s | %s\n", porcion$origen[i], porcion$edicion[i],
                  sub("^https?://[^/]+/", "", porcion$url[i]), porcion$entradas[i], porcion$metodos[i], porcion$ejemplo[i]))
    }
    cat("  por origen y edicion: ")
    cuenta <- table(paste(filas$origen, filas$edicion))
    cat(paste(names(cuenta), as.integer(cuenta), sep = "=", collapse = "; "), "\n")
  }
  mostrar("Nombres que no son ASCII, en una pagina de codigos (ni UTF-8 ni con bandera)", leidos$otra_codificacion > 0)
  mostrar("Nombres en UTF-8 con la bandera de UTF-8", leidos$utf8_bandera > 0)
  mostrar("Nombres en UTF-8 sin la bandera", leidos$utf8_sin_bandera > 0)
  mostrar("Con \"\\\" como separador", leidos$barra > 0, 12)
  mostrar("Con entradas \"..\" o rutas absolutas", leidos$puntos > 0 | leidos$absolutas > 0)
  mostrar("Con metodos que R no abre", leidos$otros_metodos > 0, 40)
  mostrar("Con archivos cifrados", leidos$cifrados > 0)
  mostrar("Con estructuras zip64", leidos$zip64, 40)
  mostrar("Con nombres que solo se distinguen por las mayusculas", leidos$colisiones > 0)
  mostrar("Con nombres que Windows no admite", leidos$reservados > 0)
  mostrar("Con zip dentro del zip", leidos$anidados > 0, 12)
  mostrar("Con rutas internas de 150 bytes o mas", leidos$largo_maximo >= 150, 30)
  cat("\nLargo de la ruta interna mas larga (bytes), cuantiles: ")
  print(stats::quantile(leidos$largo_maximo, c(0.5, 0.9, 0.99, 1)))
  cat("Las 12 rutas internas mas largas:\n")
  largas <- utils::head(leidos[order(-leidos$largo_maximo), ], 12)
  for (i in seq_len(nrow(largas))) {
    cat(sprintf("  %3d  %-20s %s -> %s\n", largas$largo_maximo[i], largas$origen[i], basename(largas$url[i]), largas$ejemplo[i]))
  }
  invisible(leidos)
}

if (!interactive() && sys.nframe() == 0L) {
  argumentos <- commandArgs(trailingOnly = TRUE)
  salida <- if (length(argumentos) >= 1) argumentos[1] else "censo_zip.csv"
  pkgload::load_all(".", quiet = TRUE)
  direcciones <- censo_direcciones()
  if (length(argumentos) >= 2) {
    direcciones <- direcciones[round(seq(1, nrow(direcciones), length.out = as.integer(argumentos[2]))), ]
  }
  message("Censo de ", nrow(direcciones), " zip ...")
  inicio <- Sys.time()
  censo <- censar(direcciones)
  utils::write.csv(censo, salida, row.names = FALSE, fileEncoding = "UTF-8")
  cat("Tiempo:", round(as.numeric(difftime(Sys.time(), inicio, units = "mins")), 1), "min\n")
  resumir_censo(censo)
}
