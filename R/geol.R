# Geologia y Fisiografia (GEOL): capas, cartas, descarga y lectura ------------------------
#
# La funcion lleva la clave con que el INEGI identifica el programa, GEOL (decision del autor,
# 29-dic-2026). El programa no se publica por años ni por series: cada tema tiene un solo
# archivo, con su propia edicion. Por eso sig_geol() no lleva `year` (decision del autor,
# 28-dic-2026). Las capas estan en la tabla `geol_capas` del registro, y las cartas, en
# `geol_cartas`.
#
#   Fisiografia, fallas, minas y rocas de todo el pais
#                                Escala 1:1 000 000 (ediciones de 2001 y 2002).
#   Fenomenos geologicos         El inventario de 2024 y, de la primera edicion (2011), las
#                                dos capas que no estan en las siguientes.
#   Costa                        De la susceptibilidad a la erosion costera, de 2024, las
#                                cuatro que no estan en el inventario.
#   Petrografia                  Muestras de roca y fosiles (2019).
#   Carta geologica              Escala 1:250 000, serie I. No hay un archivo de todo el
#                                pais, sino 142 cartas, que se eligen con `carta`. Con menos
#                                detalle, las rocas estan en la capa "rocas_nacional".
#
# La funcion devuelve cada capa como la publica el INEGI, con cuatro excepciones que avisa: la
# magnitud de los sismos, que el INEGI dejo en la geometria; el texto dañado de la petrografia
# (geol-texto.R); la proyeccion de cada carta, que se asigna, y, cuando son varias, su clave en una
# columna y sus coordenadas, que se transforman para unirlas.

# Capas y cartas ------------------------------------------------------------------------------

# Una fila por capa, en el orden del registro, con las que lee esta version del paquete (en la tabla
# `versiones`, `detalle` es el nombre de la capa). Si el INEGI publica otra edicion de una, se sigue
# descargando la primera (regla D-13), y un mensaje dice que hay otra.
geol_capas <- function() {
  capas <- registro_tabla("geol_capas")
  capas <- capas[registro_se_lee("sig_geol", capas$edicion, capas$capa), , drop = FALSE]
  capas <- capas[order(match(capas$capa, unique(capas$capa)), capas$edicion), ]
  capas <- capas[!duplicated(capas$capa), ]
  rownames(capas) <- NULL
  capas
}

# Una fila por carta, en el orden de su clave.
geol_cartas <- function() {
  registro_tabla("geol_cartas")
}

# Tamaño de la descarga de una capa en cada carta, o NA en las que no la traen.
geol_bytes_carta <- function(cartas, capa) {
  cartas[[paste0("bytes_", capa)]]
}

# Lista de las capas para los mensajes, por tema.
geol_lista_capas <- function() {
  capas <- geol_capas()
  temas <- unique(capas$base)
  partes <- vapply(temas, function(tema) {
    propias <- capas[capas$base == tema, ]
    paste0(
      toupper(substr(tema, 1, 1)), substr(tema, 2, nchar(tema)),
      if (propias$cobertura[1] == "por carta") ", con `carta`", ": ", enumerar(propias$capa), "."
    )
  }, character(1))
  paste("Capas de sig_geol().", paste(partes, collapse = " "))
}

# Claves de unas cartas para los mensajes: todas si son diez o menos o, si son mas, cuantas.
geol_nombrar_cartas <- function(claves) {
  n <- length(claves)
  if (n == 1) {
    paste("la carta", claves)
  } else if (n <= 10) {
    paste0("las cartas ", paste(claves[-n], collapse = ", "), " y ", claves[n])
  } else {
    paste(n, "cartas")
  }
}

# Validacion --------------------------------------------------------------------------------------

# Clave de una carta como la escribe el INEGI ("E14-2"), a partir de "e14-2", "E14 2", "E142"
# (como en la petrografia) o "E1402" (como en los archivos), o NA.
geol_reconocer_carta <- function(texto) {
  if (!is.character(texto) || length(texto) != 1 || is.na(texto)) {
    return(NA_character_)
  }
  partes <- regmatches(texto, regexec("^ *([A-Za-z]) *([0-9]{2})[ _-]*0?([0-9]{1,2}) *$", texto))[[1]]
  if (length(partes) == 0) NA_character_ else paste0(toupper(partes[2]), partes[3], "-", as.integer(partes[4]))
}

# Fila de la capa que nombra `capa`. Se escribe sin distinguir mayusculas, acentos, espacios ni
# guiones bajos. `carta` sirve para el error de quien empieza por el año, como en las demas
# funciones: sig_geol(2024, "sismos").
geol_capa <- function(capa, carta = NULL) {
  if (is.null(capa)) {
    detener("Debes indicar la capa en `capa`. ", geol_lista_capas())
  }
  validar_escalar(capa, "capa")
  capas <- geol_capas()
  if (parece_year(capa)) {
    segunda <- if (is.character(carta) && length(carta) == 1) rnc_normalizar(carta) else NA_character_
    pedida <- capas$capa[match(segunda, rnc_normalizar(capas$capa))]
    detener(
      "`capa = ", comillas(capa), "` no es una capa. sig_geol() no lleva el a\u00f1o, porque cada capa tiene una ",
      "sola edici\u00f3n: basta el nombre, como en sig_geol(\"", if (is.na(pedida)) "sismos" else pedida, "\").",
      if (is.na(pedida)) paste0(" ", geol_lista_capas())
    )
  }
  clave <- geol_reconocer_carta(capa)
  if (!is.na(clave) && clave %in% geol_cartas()$carta) {
    detener(
      "`capa = ", comillas(capa), "` es la clave de una carta: va en `carta`, y en `capa`, la capa. Por ejemplo, ",
      "sig_geol(\"rocas\", carta = \"", clave, "\")."
    )
  }
  if (is.character(capa)) {
    elegida <- match(rnc_normalizar(capa), rnc_normalizar(capas$capa))
    if (!is.na(elegida)) {
      return(capas[elegida, ])
    }
    # Una capa que solo lee una version posterior del paquete (regla D-14)
    todas <- registro_tabla("geol_capas")
    ajena <- match(rnc_normalizar(capa), rnc_normalizar(todas$capa))
    if (!is.na(ajena)) {
      registro_exigir_version("sig_geol", todas$edicion[ajena], todas$capa[ajena])
    }
    # El nombre del archivo del INEGI
    archivo <- match(rnc_normalizar(capa), rnc_normalizar(capas$archivo[capas$cobertura != "por carta"]))
    if (!is.na(archivo)) {
      detener(
        "`capa = ", comillas(capa), "` es el nombre del archivo del INEGI. En sig_geol() esa capa se llama \"",
        capas$capa[capas$cobertura != "por carta"][archivo], "\"."
      )
    }
  }
  detener("`capa = ", comillas(capa), "` no es una opci\u00f3n v\u00e1lida. ", geol_lista_capas())
}

# Texto que dice como se piden las cartas de una capa.
geol_ayuda_cartas <- function(capa) {
  bytes <- geol_bytes_carta(geol_cartas(), capa)
  paste0(
    "Se escribe su clave (\"E14-2\"), varias (c(\"E14-2\", \"E14-5\")) o \"nacional\", que son las ",
    sum(!is.na(bytes)), " (", tamano_texto(bytes), "). La vi\u00f1eta vignette(\"capas-geograficas\") dice cu\u00e1l ",
    "es la de cada lugar."
  )
}

# Capa de todo el pais con lo mismo que una de la carta geologica, a otra escala, para el error de
# quien no indica la carta. "" si no hay.
geol_ayuda_nacional <- function(capa) {
  capas <- geol_capas()
  otra <- capas[capas$capa == paste0(capa, "_nacional"), ]
  if (nrow(otra) == 0) {
    return("")
  }
  paste0(
    " Con menos detalle, la capa ", comillas(otra$capa), " cubre todo el pa\u00eds sin `carta` (", otra$descripcion,
    "; ", tamano_texto(otra$bytes_capa), ")."
  )
}

# Error de un valor de `carta` que no es la clave de una carta. Si es una entidad, muestra la
# llamada con las cartas que la cubren.
geol_carta_ajena <- function(valor, capa) {
  entidad <- tryCatch(estado_clave(valor, nacional = FALSE), error = function(e) NA_character_)
  if (!is.na(entidad)) {
    cartas <- geol_cartas()
    cartas <- cartas[!is.na(geol_bytes_carta(cartas, capa)), ]
    cartas <- cartas[vapply(strsplit(cartas$entidades, ",", fixed = TRUE), function(x) entidad %in% x, logical(1)), ]
    estados <- inegi_estados()
    varias <- nrow(cartas) > 1
    detener(
      "`carta = ", comillas(valor), "` es una entidad, y el INEGI publica esta capa por carta. ",
      estados$nombre[estados$clave == entidad], " est\u00e1 en ",
      if (varias) paste(nrow(cartas), "cartas") else "una carta",
      " (", tamano_texto(geol_bytes_carta(cartas, capa)), "): sig_geol(\"", capa, "\", carta = ",
      if (varias) "c(", enumerar(cartas$carta), if (varias) ")", ")."
    )
  }
  # Las de la misma hoja a escala 1:1 000 000 ("E14")
  hoja <- toupper(substr(trimws(as.character(valor)), 1, 3))
  vecinas <- geol_cartas()$carta[startsWith(geol_cartas()$carta, paste0(hoja, "-"))]
  detener(
    "`carta = ", comillas(valor), "` no es la clave de una carta. ",
    if (length(vecinas) > 0) paste0("Las que empiezan con ", hoja, " son ", enumerar(vecinas), ". "),
    geol_ayuda_cartas(capa)
  )
}

# Filas de las cartas pedidas para una capa, en el orden de sus claves. NULL si la capa es de
# todo el pais.
geol_elegir_cartas <- function(carta, capa) {
  if (capa$cobertura != "por carta") {
    if (!is.null(carta)) {
      detener(
        "La capa ", comillas(capa$capa), " es de todo el pa\u00eds y se pide sin `carta`: sig_geol(\"", capa$capa,
        "\"). El argumento es solo para ", enumerar(geol_capas()$capa[geol_capas()$cobertura == "por carta"]), "."
      )
    }
    return(NULL)
  }
  if (is.null(carta) || length(carta) == 0 || anyNA(carta)) {
    detener(
      "El INEGI publica la capa ", comillas(capa$capa), " por carta: indica cu\u00e1l en `carta`. ",
      geol_ayuda_cartas(capa$capa), geol_ayuda_nacional(capa$capa)
    )
  }
  cartas <- geol_cartas()
  bytes <- geol_bytes_carta(cartas, capa$capa)
  es_nacional <- vapply(as.list(carta), function(x) is.character(x) && normalizar_texto(x) == "nacional", logical(1))
  if (any(es_nacional)) {
    if (length(unique(as.character(carta))) > 1) {
      detener(
        "`carta = \"nacional\"` ya incluye a todas las cartas y no se combina con otras. Usa `carta = \"nacional\"` ",
        "para todo el pa\u00eds, o indica solo las cartas que necesitas."
      )
    }
    return(cartas[!is.na(bytes), ])
  }
  claves <- unique(vapply(as.list(carta), function(valor) {
    clave <- geol_reconocer_carta(valor)
    if (is.na(clave) || !clave %in% cartas$carta) geol_carta_ajena(valor, capa$capa) else clave
  }, character(1)))
  elegidas <- cartas$carta %in% claves
  sin_capa <- cartas$carta[elegidas & is.na(bytes)]
  if (length(sin_capa) == length(claves)) {
    todas <- geol_capas()$capa[geol_capas()$cobertura == "por carta"]
    primera <- cartas[cartas$carta == sin_capa[1], ]
    trae <- todas[!vapply(todas, function(x) is.na(geol_bytes_carta(primera, x)), logical(1))]
    nombre <- geol_nombrar_cartas(sin_capa)
    detener(
      toupper(substr(nombre, 1, 1)), substr(nombre, 2, nchar(nombre)), " no ",
      if (length(sin_capa) == 1) "trae" else "traen", " la capa ", comillas(capa$capa),
      if (length(sin_capa) == 1) paste0(", solo ", enumerar(trae)), "."
    )
  }
  if (length(sin_capa) > 0) {
    message(
      "La capa ", comillas(capa$capa), " no est\u00e1 en ", geol_nombrar_cartas(sin_capa),
      ": se devuelve la de las dem\u00e1s."
    )
  }
  cartas[elegidas & !is.na(bytes), ]
}

# Descarga -----------------------------------------------------------------------------------------

# Carpeta donde se guardan las descargas: la copia local del usuario si la activo (opcion
# importinegi.cache) o, si no, una carpeta temporal que dura la sesion de R. Asi, pedir otra vez
# una capa no repite la descarga.
geol_ruta_local <- function(nombre) {
  carpeta <- if (inegi_cache()) {
    file.path(inegi_cache_dir(), "geol")
  } else {
    file.path(tempdir(), "importinegi", "geol")
  }
  file.path(carpeta, nombre)
}

# Zip local con los archivos de una capa.
geol_destino <- function(capa, carta = NULL) {
  geol_ruta_local(paste0("geol_", if (is.null(carta)) capa$edicion else carta, "_", capa$capa, ".zip"))
}

# TRUE en los zip que ya se tienen, completos.
geol_guardado <- function(archivos) {
  vapply(archivos, function(ruta) file.exists(ruta) && zip_completo(ruta), logical(1), USE.NAMES = FALSE)
}

# Copia local de un producto completo. Solo existe si el servidor no atendio las solicitudes
# parciales.
geol_completo <- function(ruta) {
  geol_ruta_local(basename(ruta))
}

# Indices de un producto: el de su zip y el del zip que guarda dentro, sin comprimir (la
# fisiografia y todas las cartas menos una).
geol_indices <- function(fuente) {
  indice <- zip_fuente_indice(fuente)
  internos <- indice[grepl("[.]zip$", indice$nombre, ignore.case = TRUE) & indice$metodo == 0, ]
  c(list(indice), lapply(seq_len(nrow(internos)), function(i) {
    zip_fuente_indice(fuente, zip_fuente_datos(fuente, internos[i, ]), internos$comprimido[i])
  }))
}

# Archivos de una capa en un producto.
geol_ubicar <- function(fuente, archivo) {
  partes <- NULL
  for (indice in geol_indices(fuente)) {
    partes <- partes %||% usyv_archivos_capa(indice, archivo)
  }
  completa <- !is.null(partes) && !anyDuplicated(partes$extension) &&
    all(c("shp", "shx", "dbf") %in% partes$extension)
  if (!completa) {
    detener(
      "El archivo ", fuente$nombre, " no tiene la estructura esperada: no contiene completa la capa ",
      comillas(archivo), ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  partes
}

# Arma en `destino` un zip con los archivos de una capa ("capa.shp", "capa.dbf"...), que se
# descargan del producto del INEGI (`ruta`) sin descargar el resto. Si el servidor no atiende las
# solicitudes parciales, el producto se descarga completo, con un aviso, y se conserva (D-7).
geol_descargar <- function(ruta, archivo, bytes, destino, progreso = TRUE) {
  completo <- geol_completo(ruta)
  fuente <- if (geol_guardado(completo)) {
    zip_fuente_local(completo)
  } else {
    zip_fuente_remota(ruta, completo, tamano_texto(bytes))
  }
  partes <- geol_ubicar(fuente, archivo)
  zip_fuente_empacar(fuente, partes, paste0("capa.", partes$extension), destino, progreso = progreso)
}

# Dice que se descarga, con su edicion y su tamaño, o que se usa la copia local (`guardados`). La
# carta geologica no tiene una edicion, sino un periodo, que va en su descripcion.
geol_avisar_descarga <- function(capa, cartas, guardados) {
  que <- paste0("la capa ", comillas(capa$capa))
  origen <- paste0(" (", capa$descripcion, if (is.null(cartas)) paste0("; edici\u00f3n de ", capa$edicion), ")")
  if (is.null(cartas)) {
    if (guardados) {
      message("Usando la copia local de ", que, origen, ".")
      return(invisible(NULL))
    }
    message("Descargando ", que, origen, ": ", tamano_texto(capa$bytes_capa), " ...")
    return(invisible(NULL))
  }
  if (any(guardados)) {
    message("Usando la copia local de ", que, " de ", geol_nombrar_cartas(cartas$carta[guardados]), origen, ".")
  }
  if (!all(guardados)) {
    bytes <- geol_bytes_carta(cartas, capa$capa)[!guardados]
    message(
      "Descargando ", que, " de ", geol_nombrar_cartas(cartas$carta[!guardados]), origen, ": ", tamano_texto(bytes),
      if (sum(bytes) > rnc_limite_aviso()) ". Son muchos archivos y puede tardar varios minutos", " ..."
    )
  }
  invisible(NULL)
}

# Lectura ---------------------------------------------------------------------------------------------

# Lee la capa de un zip local. El INEGI no declara de la misma manera la codificacion del texto en
# todas: lo resuelve marcogeo_leer().
geol_leer <- function(paquete, nombre) {
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  extraido <- tryCatch(zip_extraer_completo(paquete, carpeta), error = function(e) e)
  if (inherits(extraido, "error")) {
    # Una copia dañada no debe quedarse: la siguiente llamada la descarga otra vez
    unlink(paquete)
    detener(
      "La capa ", nombre, " lleg\u00f3 incompleta o da\u00f1ada (", sub("[.]$", "", conditionMessage(extraido)),
      "). Intenta de nuevo."
    )
  }
  nombres_en_mayusculas(marcogeo_leer(file.path(carpeta, "capa.shp"), marcas = c("NULL", usyv_marcas())))
}

# Asigna a la capa de una carta la proyeccion del registro: ninguna carta la declara, salvo la
# E14-7, que declara otra, con la que quedaria corrida 200 metros. El atributo "declarada" dice cual
# declaraba.
geol_asignar_proyeccion <- function(datos, carta) {
  declarada <- crs_datum(sf::st_crs(datos))
  datos <- sf::st_set_crs(sf::st_set_crs(datos, NA), carta$proyeccion)
  attr(datos, "declarada") <- declarada
  datos
}

# Prepara la capa de una carta para unirla con otras. Cada una trae dos columnas con el numero de
# renglon, y su nombre lleva la clave de la carta ("E1402PG_" y "E1402PG_ID"): en su lugar queda
# CARTA, la primera columna, con la clave.
geol_identificar_carta <- function(datos, carta) {
  propias <- grep(paste0("^", carta$archivo), names(datos), value = TRUE, ignore.case = TRUE)
  datos$CARTA <- rep(carta$carta, nrow(datos))
  datos[, c("CARTA", setdiff(names(datos), c("CARTA", propias)))]
}

# Transforma la capa de una carta, de UTM con datum NAD27 a la Conica Conforme de Lambert con
# datum ITRF2008 (EPSG:6372), la de las capas recientes del INEGI. El cambio de datum es siempre
# el que el registro EPSG da para Mexico (1187, con 12 metros de precision). Si se dejara elegir a
# PROJ, tomaria uno distinto segun el lugar y los archivos que haya en cada equipo, con hasta 12
# metros de diferencia, y dos cartas vecinas podrian no casar.
geol_transformar <- function(datos) {
  zona <- crs_zona_utm(crs_parametros(sf::st_crs(datos)))
  origen <- paste0("+proj=utm +zone=", zona, " +ellps=clrk66 +towgs84=-12,130,190,0,0,0,0 +units=m +no_defs")
  sf::st_transform(sf::st_set_crs(sf::st_set_crs(datos, NA), origen), "EPSG:6372")
}

# Lee la capa de todo el pais.
geol_obtener_nacional <- function(capa) {
  destino <- geol_destino(capa)
  guardado <- geol_guardado(destino)
  geol_avisar_descarga(capa, NULL, guardado || geol_guardado(geol_completo(capa$ruta)))
  if (!guardado) {
    geol_descargar(capa$ruta, capa$archivo, capa$bytes, destino)
  }
  datos <- geol_leer(destino, comillas(capa$capa))
  attr(datos, "fuente") <- inegi_url(capa$ruta)
  datos
}

# Lee la capa de una o de varias cartas. Una se devuelve como la publica el INEGI; varias se
# transforman a una proyeccion comun y se unen. Las que ya se descargaron se conservan si la llamada
# falla (regla D-5).
geol_obtener_cartas <- function(capa, cartas) {
  destinos <- geol_destino(capa, cartas$carta)
  guardados <- geol_guardado(destinos)
  geol_avisar_descarga(capa, cartas, guardados | geol_guardado(geol_completo(cartas$ruta)))
  for (i in which(!guardados)) {
    archivo <- paste0(cartas$archivo[i], capa$archivo)
    tryCatch(
      geol_descargar(cartas$ruta[i], archivo, cartas$bytes[i], destinos[i], progreso = nrow(cartas) == 1),
      error = function(e) {
        listas <- sum(geol_guardado(destinos[!guardados]))
        if (listas == 0) {
          stop(e)
        }
        detener(conditionMessage(e), " ", aviso_reintento(listas))
      }
    )
  }
  partes <- lapply(seq_len(nrow(cartas)), function(i) {
    parte <- geol_leer(destinos[i], paste0(comillas(capa$capa), " de la carta ", cartas$carta[i]))
    parte <- geol_asignar_proyeccion(parte, cartas[i, ])
    if (nrow(cartas) == 1) parte else geol_transformar(geol_identificar_carta(parte, cartas[i, ]))
  })
  datos <- marcogeo_combinar(partes)
  attr(datos, "declarada") <- attr(partes[[1]], "declarada")
  attr(datos, "fuente") <- inegi_url(cartas$ruta)
  datos
}

# Lo que corrige la funcion ------------------------------------------------------------------------------

# En dos de cada tres sismos, el INEGI dejo la magnitud en "N/D" y la escribio como tercera
# coordenada del punto. Se pasa a su columna, que es texto, escrita como en los demas. Devuelve la
# capa y cuantos se completaron.
geol_completar_magnitud <- function(datos) {
  if (!"MAGNITUD" %in% names(datos)) {
    return(list(datos = datos, completados = 0))
  }
  coordenadas <- sf::st_coordinates(datos)
  if (!"Z" %in% colnames(coordenadas) || nrow(coordenadas) != nrow(datos)) {
    return(list(datos = datos, completados = 0))
  }
  altura <- coordenadas[, "Z"]
  faltan <- (is.na(datos$MAGNITUD) | datos$MAGNITUD %in% "N/D") & is.finite(altura) & altura > 0
  valores <- round(altura[faltan], 1)
  # Si la columna escribe "4.0" y no "4", tambien aqui
  con_cero <- any(grepl("[.]0$", datos$MAGNITUD))
  datos$MAGNITUD[faltan] <- if (con_cero) sprintf("%.1f", valores) else as.character(valores)
  list(datos = datos, completados = sum(faltan))
}

# Mensajes al terminar ------------------------------------------------------------------------------------
#
# Salen de los datos y no de una lista de capas, para que sirvan tambien en una edicion corregida.
# Devuelven NULL si no hay nada que decir.

geol_numero <- function(n) {
  format(n, big.mark = ",", decimal.mark = ".", scientific = FALSE)
}

geol_mensaje_edicion <- function(capa) {
  todas <- registro_tabla("geol_capas")
  posterior <- todas$edicion[todas$capa == capa$capa & todas$edicion > capa$edicion]
  if (length(posterior) == 0) {
    return(NULL)
  }
  paste0(
    "El INEGI public\u00f3 otra edici\u00f3n de esta capa, de ", max(posterior), ", que esta versi\u00f3n de ",
    "importinegi todav\u00eda no descarga."
  )
}

geol_mensaje_magnitud <- function(completados, total) {
  if (completados == 0) {
    return(NULL)
  }
  paste0(
    "En ", geol_numero(completados), " de los ", geol_numero(total), " sismos, el INEGI dej\u00f3 la magnitud en ",
    "\"N/D\" y la escribi\u00f3 en la tercera coordenada del punto: sig_geol() la pasa a `MAGNITUD`."
  )
}

# El inventario no reune los fenomenos de todo el pais con el mismo detalle, y nada en la tabla lo
# dice.
geol_mensaje_cobertura <- function(datos) {
  if (!is.character(datos[["ENTIDAD"]])) {
    return(NULL)
  }
  entidades <- unique(trimws(unlist(strsplit(datos$ENTIDAD, ",", fixed = TRUE))))
  entidades <- setdiff(entidades, c(NA, "N", "N/D"))
  paste0(
    "La capa tiene registros de ", length(entidades), " entidades, y no todas con el mismo detalle. Que un lugar no ",
    "tenga registros no significa que ah\u00ed no ocurra el fen\u00f3meno: ver ?sig_geol."
  )
}

# En la erosion de playas, la tasa trae 0 donde no hay dato o la playa crece y 1 en casi todas las
# estables.
geol_mensaje_tasa <- function(datos) {
  if (!all(c("TASA", "CONDICION") %in% names(datos))) {
    return(NULL)
  }
  ceros <- sum(datos$TASA %in% "0")
  unos <- sum(datos$TASA %in% "1" & datos$CONDICION %in% "Estable")
  if (ceros + unos == 0) {
    return(NULL)
  }
  paste0(
    "`TASA` no siempre es una medici\u00f3n: trae 0 en las ", geol_numero(ceros), " l\u00edneas con acreci\u00f3n o ",
    "sin dato, y 1 en ", geol_numero(unos), " de las estables. L\u00e9ela junto con `CONDICION`: ver ?sig_geol."
  )
}

# Renglones que repiten a otro: el mismo punto y los mismos datos. No se comparan las columnas que
# numeran los renglones (OBJECTID, CNAL_PTG_ y CNAL_PTG_I), que son las que no repiten ningun valor.
geol_mensaje_repetidos <- function(datos) {
  puntos <- sf::st_coordinates(datos)
  if (nrow(puntos) != nrow(datos)) {
    return(NULL)
  }
  tabla <- sf::st_drop_geometry(datos)
  tabla <- tabla[vapply(tabla, function(columna) anyDuplicated(columna) > 0, logical(1))]
  repetidos <- sum(duplicated(data.frame(tabla, puntos)))
  if (repetidos == 0) {
    return(NULL)
  }
  paste0(
    geol_numero(repetidos), " de las ", geol_numero(nrow(datos)), " filas repiten a otra: el mismo punto y los mismos ",
    "datos, con otro n\u00famero de registro. Qu\u00edtalas antes de contar: ver ?sig_geol."
  )
}

geol_mensaje_texto <- function(reparado) {
  if (is.null(reparado)) {
    return(NULL)
  }
  paste0(
    "El INEGI public\u00f3 esta capa con un signo cualquiera en lugar de cada letra con acento (\"aloqu,mica\"): ",
    "sig_geol() repuso la letra en ", geol_numero(reparado$celdas), " celdas. En ", geol_numero(reparado$cortadas),
    " el texto se corta donde iba el acento, y lo que segu\u00eda no est\u00e1 en el archivo: ver ?sig_geol."
  )
}

# Proyeccion de la capa. En una carta, dice que se asigno; `declarada` es el datum que declaraba su
# archivo, o NA. En varias, que se transformo.
geol_mensaje_proyeccion <- function(datos, cartas, declarada = NA_character_) {
  mensaje <- crs_mensaje(datos) %||%
    "El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella."
  if (is.null(cartas)) {
    return(mensaje)
  }
  if (nrow(cartas) == 1) {
    return(paste0(
      if (is.na(declarada)) {
        "El archivo no declara su proyecci\u00f3n cartogr\u00e1fica: se asign\u00f3 la"
      } else {
        paste0(
          "El archivo declara el datum ", declarada, ", que no corresponde a sus coordenadas: se asign\u00f3 la ",
          "proyecci\u00f3n"
        )
      },
      " que indican los metadatos del INEGI, ", sub("^[^:]*: ", "", mensaje)
    ))
  }
  c(
    paste0(
      "Se unieron ", nrow(cartas), " cartas en una sola capa. `CARTA` dice de cu\u00e1l es cada fila y sustituye a ",
      "las dos columnas con el n\u00famero de rengl\u00f3n",
      if (!all(sf::st_geometry_type(datos) %in% c("POINT", "MULTIPOINT"))) {
        ". En el l\u00edmite entre dos cartas, los pol\u00edgonos y las l\u00edneas quedan cortados"
      }, "."
    ),
    paste0(
      mensaje, " Cada carta viene en su zona UTM, con datum NAD27: sus coordenadas se transformaron para unirlas, ",
      "con una precisi\u00f3n de unos 12 metros."
    )
  )
}

# Motor de sig_geol(). Devuelve siempre una sola capa, un objeto de clase sf, con los nombres de las
# columnas en mayusculas y la de geometria llamada GEOMETRY. Un factor vale por su texto, como en el
# `estado` de las demas funciones.
geol_obtener <- function(capa, carta = NULL) {
  como_texto <- function(valor) if (is.factor(valor)) as.character(valor) else valor
  carta <- como_texto(carta)
  capa <- geol_capa(como_texto(capa), carta)
  cartas <- geol_elegir_cartas(carta, capa)
  requiere_paquete("sf")
  datos <- if (is.null(cartas)) geol_obtener_nacional(capa) else geol_obtener_cartas(capa, cartas)
  fuente <- attr(datos, "fuente")
  declarada <- attr(datos, "declarada") %||% NA_character_
  attr(datos, "declarada") <- NULL
  avisos <- geol_mensaje_edicion(capa)
  if (capa$capa == "sismos") {
    completa <- geol_completar_magnitud(datos)
    datos <- texto_poner_letras(completa$datos, "geol", capa$capa, capa$edicion)
    avisos <- c(avisos, geol_mensaje_magnitud(completa$completados, nrow(datos)))
  } else if (capa$capa %in% c("movimientos", "inundaciones", "subsidencia", "sitios_subsidencia", "colapsos")) {
    avisos <- c(avisos, geol_mensaje_cobertura(datos))
  } else if (capa$capa == "minas") {
    avisos <- c(avisos, geol_mensaje_repetidos(datos))
  } else if (capa$capa == "playas") {
    avisos <- c(avisos, geol_mensaje_tasa(datos))
  } else if (startsWith(capa$capa, "muestras_")) {
    reparado <- geol_reparar_texto(datos)
    datos <- reparado$datos
    avisos <- c(avisos, geol_mensaje_texto(reparado$cambios))
  }
  datos <- nombrar_geometria(datos)
  attr(datos, "fuente") <- fuente
  for (aviso in c(avisos, geol_mensaje_proyeccion(datos, cartas, declarada))) {
    message(aviso)
  }
  datos
}

# Consulta ---------------------------------------------------------------------------------------------------

# Capas de Geologia y Fisiografia para bases_importinegi(): una fila por tema y edicion, con sus capas
# en `tablas`. `year` es el año de la edicion o, en la carta geologica, el primero de su periodo.
geol_mb <- function(bytes) {
  mb <- bytes / 1024^2
  if (round(mb, 1) == 0) round(mb, 2) else round(mb, 1)
}
geol_bases <- function() {
  capas <- geol_capas()
  capas <- capas[order(capas$edicion), ]
  temas <- paste(capas$descripcion, capas$edicion)
  filas <- lapply(unique(temas), function(tema) {
    propias <- capas[temas == tema, ]
    data.frame(
      proyecto = "sig_geol",
      year = propias$edicion[1],
      modulo = NA_character_,
      base = propias$base[1],
      descripcion = propias$descripcion[1],
      tablas = paste(propias$capa, collapse = ", "),
      cobertura = propias$cobertura[1],
      formato = "shp",
      # Con dos decimales si con uno se redondea a cero
      tamano_mb = geol_mb(sumar_bytes(propias$bytes_capa)),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
