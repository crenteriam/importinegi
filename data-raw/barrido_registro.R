# Barrido del registro: comprueba, sin descargar los archivos, que cada
# direccion del registro siga respondiendo como se espera.
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/barrido_registro.R [salida.csv] [cuantas]
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. De cada
# archivo del registro y de cada producto del Continuo de Elevaciones Mexicano, del
# Marco Geoestadistico, de la Delimitacion de Colonias, de Geologia y Fisiografia, de la
# Red Nacional de Caminos, de Suelos, de Topografia y de Uso del Suelo y Vegetacion pide
# solo los primeros 512 bytes y anota:
#
#   - el codigo de la respuesta y si el servidor acepto la solicitud parcial;
#   - si el contenido empieza como un zip o es una pagina de "no encontrado";
#   - el tamano real del archivo (cabecera Content-Range), para compararlo con
#     el del registro, que guarda el tamano redondeado que publica el INEGI.
#
# Hace lo mismo con los tabulados en Excel que leen ca() y ena(), que el registro trae
# en ca_tablas y en ena_tablas. No pide los archivos por entidad de Topografia: estan en
# otro servidor, que deja de atender a quien le hace muchas solicitudes seguidas, y
# data-raw/topo.R los revisa uno por uno.
#
# No descarga ningun archivo completo: si el servidor ignora la solicitud
# parcial, la transferencia se corta en 1 MB. Al final revisa como envia el
# servidor el catalogo de la Red Nacional de Metadatos y mide la velocidad de
# descarga con un archivo de 58 MB.
#
# No cambia nada del paquete: escribe un CSV con una fila por direccion.

ns <- function(nombre) get(nombre, envir = asNamespace("importinegi"))

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a)) b else a

# Productos de Geologia y Fisiografia: los de todo el pais, uno para varias capas, y las cartas,
# que estan en otra tabla.
barrido_geologia <- function(tablas) {
  nacional <- tablas$geol_capas[tablas$geol_capas$cobertura == "nacional", ]
  rbind(nacional[c("edicion", "ruta", "bytes")], tablas$geol_cartas[c("edicion", "ruta", "bytes")])
}

barrido_direcciones <- function() {
  # El de la copia del repositorio, no el publicado
  tablas <- ns("registro_paquete")()
  registro <- tablas$archivos
  archivos <- data.frame(
    origen = "registro", url = ns("registro_url")(registro), bytes = registro$bytes,
    stringsAsFactors = FALSE
  )
  tabulados <- tablas$ca_tablas[nzchar(tablas$ca_tablas$tabulado), ]
  de_la_ena <- tablas$ena_tablas[nzchar(tablas$ena_tablas$tabulado), ]
  geologia <- barrido_geologia(tablas)
  productos <- rbind(
    data.frame(
      origen = "tabulados del censo agropecuario", url = ns("inegi_url")(tabulados$tabulado), bytes = tabulados$bytes,
      stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "tabulados de la encuesta agropecuaria", url = ns("inegi_url")(de_la_ena$tabulado),
      bytes = de_la_ena$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "continuo de elevaciones", url = ns("inegi_url")(tablas$cem_archivos$ruta),
      bytes = tablas$cem_archivos$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "marco geoestadistico", url = ns("inegi_url")(tablas$mg_productos$ruta),
      bytes = tablas$mg_productos$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "delimitacion de colonias", url = ns("inegi_url")(tablas$dcah_archivos$ruta),
      bytes = tablas$dcah_archivos$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "geologia y fisiografia", url = ns("inegi_url")(geologia$ruta), bytes = geologia$bytes,
      stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "red de caminos", url = ns("inegi_url")(tablas$rnc_productos$ruta),
      bytes = tablas$rnc_productos$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "suelos", url = ns("inegi_url")(tablas$suelos_capas$ruta),
      bytes = tablas$suelos_capas$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "topografia", url = ns("inegi_url")(tablas$topo_productos$ruta),
      bytes = tablas$topo_productos$bytes, stringsAsFactors = FALSE
    ),
    data.frame(
      origen = "uso del suelo y vegetacion", url = ns("inegi_url")(tablas$usyv_productos$ruta),
      bytes = tablas$usyv_productos$bytes, stringsAsFactors = FALSE
    )
  )
  todas <- rbind(archivos, productos)
  todas$url <- ns("inegi_url")(todas$url)
  todas[!duplicated(todas$url), ]
}

barrido_solicitud <- function(url) {
  solicitud <- httr2::req_headers(ns("inegi_solicitud")(url), Range = "bytes=0-511")
  httr2::req_options(solicitud, timeout = 60, maxfilesize = 1048576)
}

barrido_leer <- function(respuesta) {
  # En las solicitudes en paralelo, httr2 devuelve los codigos 4xx y 5xx como
  # error, con la respuesta dentro.
  if (inherits(respuesta, "httr2_http") && !is.null(respuesta$resp)) {
    respuesta <- respuesta$resp
  }
  if (inherits(respuesta, "error")) {
    return(list(
      estado = NA_integer_, firma = NA_character_, real = NA_real_, tipo = NA_character_,
      error = gsub("\\s+", " ", conditionMessage(respuesta))
    ))
  }
  cuerpo <- if (httr2::resp_has_body(respuesta)) httr2::resp_body_raw(respuesta) else raw()
  rango <- httr2::resp_header(respuesta, "Content-Range")
  largo <- httr2::resp_header(respuesta, "Content-Length")
  real <- if (!is.null(rango)) {
    suppressWarnings(as.numeric(sub("^.*/", "", rango)))
  } else if (!is.null(largo)) {
    suppressWarnings(as.numeric(largo))
  } else {
    NA_real_
  }
  inicio <- cuerpo[seq_len(min(200, length(cuerpo)))]
  firma <- if (length(cuerpo) >= 4 && identical(cuerpo[1:2], as.raw(c(0x50, 0x4b)))) {
    "zip"
  } else if (length(inicio) && grepl("^\\s*<(!DOCTYPE|html)", rawToChar(inicio[inicio != as.raw(0)]), ignore.case = TRUE, useBytes = TRUE)) {
    "html"
  } else {
    "otro"
  }
  list(
    estado = httr2::resp_status(respuesta), firma = firma, real = real,
    tipo = httr2::resp_content_type(respuesta) %||% NA_character_, error = NA_character_
  )
}

# `simultaneas`: solicitudes en paralelo; `pausa`: segundos entre lotes.
barrer_registro <- function(direcciones = barrido_direcciones(), simultaneas = 6, pausa = 0.2, avisar = 500) {
  lotes <- split(seq_len(nrow(direcciones)), ceiling(seq_len(nrow(direcciones)) / simultaneas))
  filas <- vector("list", nrow(direcciones))
  for (lote in lotes) {
    respuestas <- httr2::req_perform_parallel(lapply(direcciones$url[lote], barrido_solicitud), on_error = "continue")
    for (k in seq_along(lote)) filas[[lote[k]]] <- barrido_leer(respuestas[[k]])
    if (max(lote) %/% avisar != (min(lote) - 1) %/% avisar) message("  ", max(lote), " de ", nrow(direcciones))
    Sys.sleep(pausa)
  }
  resultado <- cbind(direcciones, do.call(rbind, lapply(filas, as.data.frame, stringsAsFactors = FALSE)))
  esperado_zip <- grepl("\\.(zip|xlsx)$", resultado$url, ignore.case = TRUE)
  resultado$diferencia <- round(resultado$real / resultado$bytes - 1, 4)
  # El corte en 1 MB se anota aparte: quiere decir que el servidor ignoro la
  # solicitud parcial y empezo a enviar el archivo completo.
  ignora <- !is.na(resultado$error) & grepl("maximum (allowed )?file size", resultado$error, ignore.case = TRUE)
  resultado$juicio <- with(resultado, ifelse(ignora, "ignora la solicitud parcial",
    ifelse(!is.na(error), "sin respuesta",
    ifelse(estado == 404 | firma == "html", "no publicado",
    ifelse(!estado %in% c(200, 206), paste("codigo", estado),
    ifelse(esperado_zip & firma != "zip", "no es zip",
    ifelse(estado == 200 & is.na(real), "sin tamano",
    ifelse(!is.na(diferencia) & abs(diferencia) > 0.05, "cambio de tamano", "bien"))))))))
  resultado$parcial <- resultado$estado == 206
  resultado
}

resumir_barrido <- function(barrido) {
  cat("Direcciones revisadas:", nrow(barrido), "\n")
  print(table(barrido$origen, barrido$juicio))
  cat("Aceptan la solicitud parcial (206):", sum(barrido$parcial, na.rm = TRUE), "de", sum(!is.na(barrido$estado)), "\n")
  cat("Con tamano real:", sum(!is.na(barrido$real)), "| sin tamano en el registro:", sum(is.na(barrido$bytes)), "\n")
  con_los_dos <- barrido[!is.na(barrido$diferencia), ]
  if (nrow(con_los_dos)) {
    cat("Diferencia entre el tamano real y el del registro (proporcion): ")
    print(round(stats::quantile(abs(con_los_dos$diferencia), c(0.5, 0.9, 0.99, 1)), 4))
  }
  # Observacion O-9: el registro guarda el tamano que publica el INEGI,
  # redondeado. Cuantos tamanos anunciaria distinto el paquete (tamano_texto())
  # si guardara el real.
  if (nrow(con_los_dos)) {
    anuncia <- function(bytes) vapply(bytes, ns("tamano_texto"), character(1))
    con_los_dos$anuncia <- anuncia(con_los_dos$bytes)
    con_los_dos$anunciaria <- anuncia(con_los_dos$real)
    distinto <- con_los_dos$anuncia != con_los_dos$anunciaria
    cat("@@|tamano|comparados=", nrow(con_los_dos), "|anuncio_distinto=", sum(distinto),
        "|mas_de_5=", sum(abs(con_los_dos$diferencia) > 0.05), "|mas_de_20=", sum(abs(con_los_dos$diferencia) > 0.2),
        "|mas_del_doble=", sum(con_los_dos$diferencia > 1 | con_los_dos$diferencia < -0.5), "\n", sep = "")
    cat("@@|tamano|por_origen|", paste(names(table(con_los_dos$origen[distinto])),
                                       as.integer(table(con_los_dos$origen[distinto])), sep = "=", collapse = ";"), "\n", sep = "")
    mayores <- utils::head(con_los_dos[order(-abs(log(con_los_dos$real / con_los_dos$bytes))), ], 40)
    for (i in seq_len(nrow(mayores))) {
      cat("@@|tamano|mayor|", sub("^https?://[^/]+/", "", mayores$url[i]), "|", mayores$anuncia[i], "|",
          mayores$anunciaria[i], "|", mayores$diferencia[i], "\n", sep = "")
    }
  }
  cat("Tipos de contenido:\n")
  print(utils::head(sort(table(barrido$tipo, useNA = "ifany"), decreasing = TRUE), 12))
  malas <- barrido[barrido$juicio != "bien", ]
  if (nrow(malas)) {
    cat("\nPor revisar (", nrow(malas), "):\n", sep = "")
    for (i in seq_len(min(nrow(malas), 300))) {
      cat(sprintf(
        "  %-28s %s | registro %s, real %s | %s\n", malas$juicio[i], malas$url[i],
        format(malas$bytes[i], big.mark = ","), format(malas$real[i], big.mark = ","), malas$error[i] %||% ""
      ))
    }
  }
  invisible(malas)
}

# Catalogo de la Red Nacional de Metadatos: como declara el servidor el tamano
# de la respuesta (Content-Length o envio por tramos) y cuanto tarda.
barrido_catalogo <- function() {
  url <- ns("inegi_url")(ns("catalogo_url_exportacion")())
  inicio <- Sys.time()
  respuesta <- tryCatch(httr2::req_perform(ns("inegi_solicitud")(url)), error = function(e) e)
  segundos <- round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1)
  if (inherits(respuesta, "error")) {
    cat("Catalogo: sin respuesta (", gsub("\\s+", " ", conditionMessage(respuesta)), ")\n", sep = "")
    return(invisible(NULL))
  }
  cuerpo <- if (httr2::resp_has_body(respuesta)) httr2::resp_body_raw(respuesta) else raw()
  cat(
    "Catalogo: codigo ", httr2::resp_status(respuesta), "; ", length(cuerpo), " bytes en ", segundos, " s",
    "; Content-Length: ", httr2::resp_header(respuesta, "Content-Length") %||% "no",
    "; Transfer-Encoding: ", httr2::resp_header(respuesta, "Transfer-Encoding") %||% "no",
    "; Content-Encoding: ", httr2::resp_header(respuesta, "Content-Encoding") %||% "no",
    "; termina en salto de linea: ", if (length(cuerpo) && cuerpo[length(cuerpo)] == as.raw(0x0a)) "si" else "no",
    "; lineas: ", sum(cuerpo == as.raw(0x0a)), "\n",
    sep = ""
  )
  invisible(respuesta)
}

# Velocidad de descarga con un archivo mediano (gastos de los hogares de la
# ENIGH 2024, 58 MB), sin leerlo.
barrido_velocidad <- function() {
  archivos <- ns("enigh_archivos")("enigh_ns", 2024L)
  fila <- archivos[grepl("gastoshogar", archivos$url), ][1, ]
  destino <- tempfile(fileext = ".zip")
  on.exit(unlink(destino), add = TRUE)
  inicio <- Sys.time()
  respuesta <- tryCatch(
    httr2::req_perform(ns("inegi_solicitud")(ns("inegi_url")(fila$url)), path = destino),
    error = function(e) e
  )
  segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  if (inherits(respuesta, "error")) {
    cat("Velocidad: sin respuesta (", gsub("\\s+", " ", conditionMessage(respuesta)), ")\n", sep = "")
    return(invisible(NULL))
  }
  mb <- file.size(destino) / 2^20
  cat(sprintf(
    "Velocidad: %s, %.1f MB en %.1f s = %.2f MB/s (codigo %s)\n",
    basename(fila$url), mb, segundos, mb / segundos, httr2::resp_status(respuesta)
  ))
  invisible(mb / segundos)
}

if (!interactive() && sys.nframe() == 0L) {
  argumentos <- commandArgs(trailingOnly = TRUE)
  pkgload::load_all(".", quiet = TRUE)
  direcciones <- barrido_direcciones()
  if (length(argumentos) > 1) {
    direcciones <- direcciones[seq_len(min(nrow(direcciones), as.integer(argumentos[2]))), ]
  }
  inicio <- Sys.time()
  barrido <- barrer_registro(direcciones)
  cat("Barrido en", round(as.numeric(difftime(Sys.time(), inicio, units = "mins")), 1), "minutos\n")
  utils::write.csv(barrido, if (length(argumentos)) argumentos[1] else "barrido_registro.csv", row.names = FALSE)
  resumir_barrido(barrido)
  barrido_catalogo()
  barrido_velocidad()
}
