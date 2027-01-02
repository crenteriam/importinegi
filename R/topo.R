# Topografia Base (TOPO): ediciones, capas, descarga y lectura --------------------------------
#
# El INEGI publica cada año, desde 2023, un conjunto de todo el pais a escala 1:50 000, con 95 capas
# en un zip de cerca de 13 GB, y publico uno a escala 1:250 000 en 2023, con 66. De cada zip se
# descargan solo los archivos de la capa que se pide, con solicitudes parciales (ver "Fuentes" en
# utils-zip-remoto.R). Casi todas las capas pesan menos de 60 MB.
#
# Dos son mucho mas grandes y vienen en varias partes: las curvas de nivel (8 GB) y las corrientes
# de agua (2.7 GB). De una edicion, el INEGI publica ademas un zip por entidad, y de ahi salen las
# dos. Que se ofrece de cada capa depende de su tamaño (topo_claves()), no de su nombre.
#
# Las ediciones, las capas y los archivos por entidad estan en el registro: `topo_productos` (una
# fila por edicion y escala), `topo_capas` (una por capa de cada edicion, con sus archivos y su
# tamaño), `topo_entidades` (una por archivo de entidad) y `topo_nombres` (el tema y la descripcion
# de cada capa).
#
# La funcion devuelve cada capa como la publica el INEGI: no cambia la geometria, las coordenadas
# ni los datos. Solo une lo que viene en partes, y lo avisa.

# Ediciones -------------------------------------------------------------------------------------

# "1:50 000", como escribe el INEGI la escala.
topo_nombrar_escala <- function(escala) {
  paste0("1:", vapply(escala, format, character(1), big.mark = " ", scientific = FALSE, trim = TRUE))
}

# Tabla del registro con la escala como numero. En el registro es un texto, como la del Marco
# Geoestadistico ("1:20 000"), que esta en una columna con el mismo nombre.
topo_tabla <- function(nombre) {
  tabla <- registro_tabla(nombre)
  tabla$escala <- as.integer(tabla$escala)
  tabla
}

# Una fila por edicion y escala, de la mas antigua a la mas reciente.
topo_ediciones <- function() {
  ediciones <- topo_tabla("topo_productos")
  se_lee <- registro_se_lee("sig_topo", ediciones$year, topo_nombrar_escala(ediciones$escala))
  ediciones <- ediciones[se_lee, , drop = FALSE]
  ediciones <- ediciones[order(ediciones$escala, ediciones$year), ]
  rownames(ediciones) <- NULL
  ediciones
}

# Archivos por entidad de una edicion, uno por clave. Sin filas si la edicion no los tiene.
topo_entidades <- function(edicion) {
  archivos <- topo_tabla("topo_entidades")
  archivos <- archivos[archivos$year == edicion$year & archivos$escala == edicion$escala, ]
  archivos <- archivos[order(archivos$entidad), ]
  rownames(archivos) <- NULL
  archivos
}

# La edicion mas reciente que tiene archivos por entidad, o ninguna fila.
topo_edicion_entidades <- function() {
  ediciones <- topo_ediciones()
  archivos <- topo_tabla("topo_entidades")
  con_ellos <- paste(ediciones$year, ediciones$escala) %in% paste(archivos$year, archivos$escala)
  utils::tail(ediciones[con_ellos, ], 1)
}

# Valida `escala` y la devuelve como numero. Acepta el denominador (50000, "50000") y la escala
# como la escribe el INEGI ("1:50 000").
topo_escala <- function(escala) {
  validar_escalar(escala, "escala")
  escalas <- sort(unique(topo_ediciones()$escala))
  escrita <- if (is.numeric(escala)) format(escala, scientific = FALSE, trim = TRUE) else as.character(escala)
  digitos <- gsub(" ", "", normalizar_texto(sub("^ *1 *:", "", escrita)), fixed = TRUE)
  numero <- if (grepl("^[0-9]{1,9}$", digitos) && !grepl("^ *-", escrita)) as.integer(digitos) else NA_integer_
  if (!numero %in% escalas) {
    opciones <- paste0(format(escalas, scientific = FALSE, trim = TRUE), " (", topo_nombrar_escala(escalas), ")")
    detener(
      "`escala = ", if (is.numeric(escala)) escrita else comillas(escala), "` no es una opci\u00f3n v\u00e1lida. ",
      "Escalas de sig_topo(): ", paste(opciones, collapse = " y "), "."
    )
  }
  numero
}

# Llamada a la funcion, escrita para los mensajes.
topo_llamada <- function(year, capa, estado = NULL, escala = 50000) {
  paste0(
    "sig_topo(", year, ", ", comillas(capa),
    if (length(estado) == 1) paste0(", estado = ", comillas(estado)),
    if (length(estado) > 1) paste0(", estado = c(", enumerar(estado), ")"),
    if (escala != 50000) paste0(", escala = ", format(escala, scientific = FALSE)), ")"
  )
}

# Nota del error de un año anterior a la primera edicion.
topo_nota_year <- function(numero) {
  primera <- min(topo_ediciones()$year)
  if (numero >= primera) {
    return("")
  }
  paste0(
    "El INEGI publica cada a\u00f1o el conjunto de todo el pa\u00eds desde ", primera, ": lo anterior est\u00e1 por ",
    "cartas o en el conjunto 1968-2018, que la funci\u00f3n no descarga. "
  )
}

# Fila de la edicion que corresponde a `year` y a `escala`. Los errores dicen tambien que años
# tiene la otra escala.
topo_edicion <- function(year, escala) {
  ediciones <- topo_ediciones()
  propias <- ediciones[ediciones$escala == escala, ]
  otras <- setdiff(ediciones$escala, escala)
  cierre <- paste0(
    " Son los de la escala ", topo_nombrar_escala(escala), ".",
    paste0(vapply(otras, function(otra) {
      paste0(
        " Con `escala = ", format(otra, scientific = FALSE), "` est\u00e1 la ", topo_nombrar_escala(otra), ", de ",
        topo_lista(ediciones$year[ediciones$escala == otra]), "."
      )
    }, character(1)), collapse = "")
  )
  # Quien empieza por la capa: sig_topo("presa_l", 2026)
  if (is.character(year) && length(year) == 1 && !is.na(year) && !parece_year(year)) {
    nombrada <- topo_buscar_capa(year)
    if (length(nombrada) > 0) {
      detener(
        "`year = ", comillas(year), "` no es un a\u00f1o. Si es la capa, va en `capa`: ",
        topo_llamada(max(propias$year), nombrada[1], escala = escala), ". A\u00f1os disponibles en sig_topo(): ",
        enumerar(propias$year), ".", cierre
      )
    }
  }
  numero <- validar_year(year, propias$year, "sig_topo", nota = topo_nota_year, cierre = cierre)
  propias[propias$year == numero, ]
}

# Capas -----------------------------------------------------------------------------------------

# Bytes a partir de los cuales una capa de todo el pais solo se descarga si se pide con
# estado = "nacional", y bytes a partir de los cuales no se ofrece: no cabe en la memoria de casi
# ninguna computadora. Entre las dos estan las corrientes de agua; sobre la segunda, las curvas de
# nivel.
topo_limites <- function() {
  c(grande = 1024^3, excesiva = 4 * 1024^3)
}

# Capas de una edicion, con su tema y su descripcion, en el orden de sus temas. Sin `edicion`, las
# de todas.
topo_capas <- function(edicion = NULL) {
  capas <- topo_tabla("topo_capas")
  if (is.null(edicion)) {
    ediciones <- topo_ediciones()
    capas <- capas[paste(capas$year, capas$escala) %in% paste(ediciones$year, ediciones$escala), ]
  } else {
    capas <- capas[capas$year == edicion$year & capas$escala == edicion$escala, ]
  }
  nombres <- registro_tabla("topo_nombres")
  fila <- match(capas$capa, nombres$capa)
  capas$tema <- nombres$tema[fila]
  capas$descripcion <- nombres$descripcion[fila]
  capas <- capas[order(fila, capas$escala, capas$year), ]
  rownames(capas) <- NULL
  capas
}

# Archivos del INEGI que forman una capa: uno o, en las mas grandes, varias partes.
topo_archivos <- function(capa) {
  strsplit(capa$archivo, ",", fixed = TRUE)[[1]]
}

# Nombres de las capas que corresponden a un texto: la del nombre exacto o la del archivo del INEGI
# ("presa250_l") y, si no hay, las que se llaman asi sin la terminacion ("presa"; "escuela", que son
# dos). Sin distinguir mayusculas, acentos, espacios ni guiones bajos.
topo_buscar_capa <- function(texto, capas = topo_capas()) {
  buscada <- rnc_normalizar(texto)
  exactas <- buscada == rnc_normalizar(capas$capa) | buscada == rnc_normalizar(capas$archivo)
  if (!any(exactas)) {
    exactas <- buscada == rnc_normalizar(sub("_[alp]$", "", capas$capa))
  }
  unique(capas$capa[exactas])
}

# "escuela_a" (poligonos), "escuela_p" (puntos)
topo_nombrar_geometria <- function(capas) {
  tipos <- c(a = "pol\u00edgonos", l = "l\u00edneas", p = "puntos")
  paste0(comillas(capas), " (", tipos[sub("^.*_", "", capas)], ")")
}

# Lista con "y" antes del ultimo elemento.
topo_lista <- function(elementos) {
  n <- length(elementos)
  if (n < 2) elementos else paste(paste(elementos[-n], collapse = ", "), "y", elementos[n])
}

# Donde se consultan las capas. Son demasiadas para listarlas en un mensaje.
topo_ayuda_capas <- function(edicion, capas) {
  ejemplos <- c(intersect(c("presa_l", "pozo_p", "localidad_a"), capas$capa), capas$capa)[1:3]
  paste0(
    "La edici\u00f3n de ", edicion$year, " a escala ", topo_nombrar_escala(edicion$escala), " tiene ", nrow(capas),
    " capas, como ", topo_lista(comillas(ejemplos)), ". La vi\u00f1eta vignette(\"capas-geograficas\") las describe, y ",
    "bases_importinegi(\"sig_topo\") las lista."
  )
}

# Capas que describe un texto ("rios", "curvas de nivel", "hospitales"): las que tienen todas sus
# palabras en el nombre o en la descripcion, sin contar el plural. Devuelve las filas.
topo_parecidas <- function(texto, capas) {
  palabras <- strsplit(normalizar_texto(texto), " ", fixed = TRUE)[[1]]
  palabras <- setdiff(palabras, c("", "a", "al", "de", "del", "el", "en", "la", "las", "lo", "los", "y"))
  if (length(palabras) == 0) {
    return(capas[0, ])
  }
  raices <- ifelse(nchar(palabras) > 3, sub("(es|s)$", "", palabras), palabras)
  contenido <- paste0(" ", normalizar_texto(paste(gsub("_", " ", capas$capa), capas$descripcion)))
  estan <- vapply(raices, function(raiz) grepl(paste0(" ", raiz), contenido, fixed = TRUE), logical(nrow(capas)))
  capas[rowSums(matrix(estan, nrow = nrow(capas))) == length(raices), ]
}

# "¿Quisiste decir ...?", o NULL si no hay ninguna parecida o si son demasiadas para ayudar. Las que tienen
# la misma descripcion (las escuelas, en poligonos y en puntos) van juntas.
topo_sugerir <- function(texto, capas) {
  parecidas <- topo_parecidas(texto, capas)
  if (nrow(parecidas) == 0 || nrow(parecidas) > 6) {
    return(NULL)
  }
  opciones <- vapply(unique(parecidas$descripcion), function(descripcion) {
    paste0(
      topo_lista(comillas(parecidas$capa[parecidas$descripcion == descripcion])), " (", tolower(substr(descripcion, 1, 1)),
      substr(descripcion, 2, nchar(descripcion)), ")"
    )
  }, character(1), USE.NAMES = FALSE)
  paste0("\u00bfQuisiste decir ", paste(opciones, collapse = " o "), "? ")
}

# Valida `capa` y devuelve su fila en el registro. `estado` sirve para el error de quien los escribe
# al reves.
topo_capa <- function(capa, edicion, estado = NULL) {
  capas <- topo_capas(edicion)
  ayuda <- topo_ayuda_capas(edicion, capas)
  if (is.null(capa)) {
    detener("Debes indicar la capa en `capa`. ", ayuda)
  }
  validar_escalar(capa, "capa")
  if (!is.character(capa)) {
    detener("`capa` debe ser el nombre de una capa, entre comillas (por ejemplo, \"presa_l\"). ", ayuda)
  }
  elegida <- topo_buscar_capa(capa, capas)
  if (length(elegida) == 1) {
    return(capas[capas$capa == elegida, ])
  }
  if (length(elegida) > 1) {
    detener(
      "Hay ", length(elegida), " capas con el nombre ", comillas(capa), ": ",
      topo_lista(topo_nombrar_geometria(elegida)), ". Elige una. Para reunir todos los objetos hacen falta ",
      if (length(elegida) == 2) "las dos." else "todas."
    )
  }
  # Una capa que esta en otra edicion o en la otra escala
  ajena <- topo_buscar_capa(capa)
  if (length(ajena) > 0) {
    detener(
      "La edici\u00f3n de ", edicion$year, " a escala ", topo_nombrar_escala(edicion$escala), " no tiene la capa ",
      comillas(ajena[1]), " entre las que descarga la funci\u00f3n.", topo_alternativas(ajena[1], edicion)
    )
  }
  # Una entidad: sig_topo(2025, "Jalisco", "presa_l")
  entidad <- tryCatch(estado_clave(capa), error = function(e) NA_character_)
  if (!is.na(entidad)) {
    nombrada <- if (is.character(estado) && length(estado) == 1) topo_buscar_capa(estado, capas)
    ejemplo <- c(nombrada, "presa_l")[1]
    detener(
      "`capa = ", comillas(capa), "` es una entidad: va en `estado`, y en `capa`, la capa. Por ejemplo, ",
      topo_llamada(topo_edicion_entidades()$year, ejemplo, estado = capa), "."
    )
  }
  sugerencia <- topo_sugerir(capa, capas)
  detener(
    "`capa = ", comillas(capa), "` no es una opci\u00f3n v\u00e1lida. ", sugerencia,
    if (is.null(sugerencia)) {
      ayuda
    } else {
      paste0(
        "La vi\u00f1eta vignette(\"capas-geograficas\") describe las ", nrow(capas), " capas de la edici\u00f3n de ",
        edicion$year, "."
      )
    }
  )
}

# Entidades -------------------------------------------------------------------------------------

# Otras maneras de obtener una capa que no se puede descargar como se pidio, para los errores: por
# entidad, de todo el pais en otra edicion de la misma escala y de todo el pais en la otra escala.
topo_alternativas <- function(capa, edicion, entidades = TRUE, ediciones = TRUE) {
  limites <- topo_limites()
  todas <- topo_capas()
  todas <- todas[todas$capa == capa & todas$bytes_capa <= limites[["excesiva"]], ]
  textos <- character()
  por_entidad <- topo_edicion_entidades()
  if (entidades && nrow(por_entidad) == 1 && capa %in% topo_capas(por_entidad)$capa) {
    textos <- paste0(
      "Por entidad est\u00e1 en la edici\u00f3n de ", por_entidad$year, ": ",
      topo_llamada(por_entidad$year, capa, estado = "Aguascalientes", escala = por_entidad$escala), "."
    )
  }
  misma <- todas[todas$escala == edicion$escala & todas$year != edicion$year, ]
  if (ediciones && nrow(misma) > 0) {
    ultima <- misma[which.max(misma$year), ]
    textos <- c(textos, paste0(
      "De todo el pa\u00eds est\u00e1 en ", topo_lista(misma$year), " (", tamano_texto(ultima$bytes_capa), " en ",
      ultima$year, "): ", topo_llamada(
        ultima$year, capa, estado = if (ultima$bytes_capa > limites[["grande"]]) "nacional", escala = ultima$escala
      ), "."
    ))
  }
  otra <- todas[todas$escala != edicion$escala, ]
  if (nrow(otra) > 0) {
    ultima <- otra[which.max(otra$year), ]
    textos <- c(textos, paste0(
      "De todo el pa\u00eds", if (ultima$escala > edicion$escala) ", con menos detalle,", " est\u00e1 a escala ",
      topo_nombrar_escala(ultima$escala), " (", tamano_texto(ultima$bytes_capa), "): ",
      topo_llamada(ultima$year, capa, escala = ultima$escala), "."
    ))
  }
  if (length(textos) == 0) "" else paste0(" ", paste(textos, collapse = " "))
}

# Claves de lo que hay que descargar: "00", el archivo de todo el pais, o las de una o varias
# entidades. Depende del tamaño de la capa y de que la edicion tenga archivos por entidad.
#
#   estado             Con archivos por entidad         Sin ellos
#   NULL               Todo el pais o, si la capa es    Todo el pais o, si la capa es
#                      muy grande, Aguascalientes, con  muy grande, un error que dice
#                      un aviso                         como pedirla
#   "nacional"         Todo el pais o, si la capa es excesiva, un error
#   una o varias       Sus archivos                     Un error que dice en que edicion
topo_claves <- function(estado, capa, edicion) {
  limites <- topo_limites()
  hay_entidades <- nrow(topo_entidades(edicion)) > 0
  grande <- capa$bytes_capa > limites[["grande"]]
  excesiva <- capa$bytes_capa > limites[["excesiva"]]
  peso <- tamano_texto(capa$bytes_capa)
  if (is.null(estado)) {
    if (!grande) {
      return("00")
    }
    if (hay_entidades) {
      message(
        "No indicaste `estado`: se descarga la capa de Aguascalientes. ",
        if (excesiva) {
          paste0(
            "La de todo el pa\u00eds pesa ", peso, " y no se descarga completa.",
            topo_alternativas(capa$capa, edicion, entidades = FALSE)
          )
        } else {
          paste0("Para todo el pa\u00eds usa estado = \"nacional\" (", peso, ").")
        }
      )
      return("01")
    }
    detener(
      "La capa ", comillas(capa$capa), " de todo el pa\u00eds pesa ", peso,
      if (excesiva) {
        " y no se descarga completa."
      } else {
        paste0(". Para descargarla completa, usa estado = \"nacional\": ", topo_llamada(
          edicion$year, capa$capa, estado = "nacional", escala = edicion$escala
        ), ".")
      },
      topo_alternativas(capa$capa, edicion, ediciones = excesiva)
    )
  }
  topo_estado_ajeno(estado, capa, edicion)
  claves <- sort(estados_claves(estado))
  if ("00" %in% claves) {
    if (excesiva) {
      detener(
        "La capa ", comillas(capa$capa), " de todo el pa\u00eds pesa ", peso, " y no se descarga completa.",
        topo_alternativas(capa$capa, edicion)
      )
    }
    return("00")
  }
  if (!hay_entidades) {
    topo_sin_entidades(claves, capa, edicion)
  }
  claves
}

# Error de un valor de `estado` que es la escala.
topo_estado_ajeno <- function(estado, capa, edicion) {
  if (length(estado) != 1 || is.na(estado) || !is.na(suppressWarnings(as.numeric(estado))) && as.numeric(estado) < 100) {
    return(invisible(NULL))
  }
  escala <- tryCatch(topo_escala(estado), error = function(e) NA_integer_)
  if (!is.na(escala)) {
    ediciones <- topo_ediciones()
    years <- ediciones$year[ediciones$escala == escala]
    detener(
      "`estado = ", if (is.numeric(estado)) format(estado, scientific = FALSE) else comillas(estado),
      "` no es una entidad. Si es la escala, va en `escala`: ",
      topo_llamada(if (edicion$year %in% years) edicion$year else max(years), capa$capa, escala = escala), "."
    )
  }
}

# Error de quien pide una entidad en una edicion que el INEGI solo publica para todo el pais.
topo_sin_entidades <- function(claves, capa, edicion) {
  estados <- inegi_estados()
  pedidas <- estados$nombre[match(claves, estados$clave)]
  por_entidad <- topo_edicion_entidades()
  grande <- capa$bytes_capa > topo_limites()[["grande"]]
  excesiva <- capa$bytes_capa > topo_limites()[["excesiva"]]
  detener(
    "El INEGI publica la edici\u00f3n de ", edicion$year, " a escala ", topo_nombrar_escala(edicion$escala),
    " solo para todo el pa\u00eds",
    if (excesiva) {
      "."
    } else {
      paste0(", y se pide ", if (grande) "con estado = \"nacional\"" else "sin `estado`", ": ", topo_llamada(
        edicion$year, capa$capa, estado = if (grande) "nacional", escala = edicion$escala
      ), ".")
    },
    if (nrow(por_entidad) == 1 && capa$capa %in% topo_capas(por_entidad)$capa) {
      paste0(
        " Por entidad est\u00e1 la de ", por_entidad$year,
        if (por_entidad$escala != edicion$escala) paste0(", a escala ", topo_nombrar_escala(por_entidad$escala)), ": ",
        topo_llamada(por_entidad$year, capa$capa, estado = pedidas, escala = por_entidad$escala), "."
      )
    }
  )
}

# Descarga --------------------------------------------------------------------------------------

# Carpeta donde se guardan las descargas: la copia local del usuario si la activo (opcion
# importinegi.cache) o, si no, una carpeta temporal que dura la sesion de R. Asi, pedir otra vez una
# capa no repite la descarga, y si una llamada de varias partes se interrumpe, las que ya llegaron se
# conservan (regla D-5).
topo_ruta_local <- function(nombre) {
  carpeta <- if (inegi_cache()) {
    file.path(inegi_cache_dir(), "topo")
  } else {
    file.path(tempdir(), "importinegi", "topo")
  }
  file.path(carpeta, nombre)
}

# Zip local con los archivos de una capa (o de una de sus partes). Lleva el año y la escala: los
# archivos por entidad se llaman igual en todas las ediciones.
topo_destino <- function(edicion, clave, archivo) {
  topo_ruta_local(paste0("topo_", edicion$year, "_", edicion$escala / 1000, "_", clave, "_", archivo, ".zip"))
}

# TRUE en los zip que ya se tienen, completos.
topo_guardado <- function(rutas) {
  vapply(rutas, function(ruta) file.exists(ruta) && zip_completo(ruta), logical(1), USE.NAMES = FALSE)
}

# Fuente de un zip del INEGI. Si el servidor no atiende la solicitud parcial, se descarga completo y
# se conserva (regla D-7), salvo los de todo el pais a escala 1:50 000, que pesan 13 GB.
topo_fuente <- function(ruta, bytes, completo) {
  if (topo_guardado(completo)) {
    return(zip_fuente_local(completo))
  }
  zip_fuente_remota(
    inegi_url(ruta), completo, tamano_texto(bytes), permitir_completo = bytes <= topo_limites()[["excesiva"]]
  )
}

# Filas de los archivos de una capa en el indice de un zip, o NULL si no esta.
topo_ubicar <- function(fuente, archivo) {
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), archivo)
  if (is.null(partes)) {
    return(NULL)
  }
  if (anyDuplicated(partes$extension) || !all(c("shp", "shx", "dbf") %in% partes$extension)) {
    detener(
      "El archivo ", fuente$nombre, " no tiene la estructura esperada: no contiene completa la capa ",
      comillas(archivo), ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  partes
}

# "(escala 1:50 000, edicion de 2026)"
topo_origen <- function(edicion) {
  paste0(" (escala ", topo_nombrar_escala(edicion$escala), ", edici\u00f3n de ", edicion$year, ")")
}

# Dice que se descarga, con su tamaño. `bytes` y `sin_comprimir` son los de lo que falta.
topo_avisar_descarga <- function(que, edicion, bytes, sin_comprimir) {
  message(
    "Descargando ", que, topo_origen(edicion), ": ", tamano_texto(bytes),
    if (sumar_bytes(bytes) > rnc_limite_aviso()) {
      paste0(" (", tamano_texto(sin_comprimir), " sin comprimir). Puede tardar varios minutos")
    }, " ..."
  )
}

# Empaca los archivos de una capa en su zip local. `listas` son los que ya se descargaron en esta
# llamada: si uno falla, el error dice que se conservan (regla D-5).
topo_empacar <- function(fuente, partes, destino, listas = 0, progreso = TRUE) {
  tryCatch(
    zip_fuente_empacar(fuente, partes, paste0("capa.", partes$extension), destino, progreso = progreso),
    error = function(e) {
      if (listas == 0) {
        stop(e)
      }
      detener(conditionMessage(e), " ", aviso_reintento(listas))
    }
  )
}

# Zip locales de la capa de todo el pais: uno por cada archivo en que la publica el INEGI.
topo_paquetes_nacional <- function(capa, edicion) {
  archivos <- topo_archivos(capa)
  destinos <- topo_destino(edicion, "00", archivos)
  que <- paste0("la capa ", comillas(capa$capa))
  faltan <- which(!topo_guardado(destinos))
  if (length(faltan) == 0) {
    message("Usando la copia local de ", que, topo_origen(edicion), ".")
    return(destinos)
  }
  fuente <- topo_fuente(edicion$ruta, edicion$bytes, topo_ruta_local(basename(edicion$ruta)))
  partes <- lapply(archivos[faltan], function(archivo) {
    topo_ubicar(fuente, archivo) %||% detener(
      "El archivo ", fuente$nombre, " no tiene la estructura esperada: no contiene la capa ", comillas(archivo),
      ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  })
  sumar <- function(columna) sum(vapply(partes, function(x) sum(x[[columna]]), numeric(1)))
  topo_avisar_descarga(que, edicion, sumar("comprimido"), sumar("tamano"))
  for (i in seq_along(faltan)) {
    topo_empacar(fuente, partes[[i]], destinos[faltan[i]], listas = i - 1)
  }
  destinos
}

# Año de la edicion que dicen los metadatos de un archivo por entidad ("Title: Conjunto nacional de
# informacion topografica a escala 1:50 000, 2025"), o NA.
topo_year_metadatos <- function(fuente) {
  indice <- zip_fuente_indice(fuente)
  textos <- indice[grepl("(^|/)metadatos/[^/]+[.]txt$", indice$nombre, ignore.case = TRUE), ]
  # El primero es el mas corto: pesa 1.5 KB
  textos <- textos[order(textos$comprimido), ]
  extraido <- tempfile("importinegi_")
  on.exit(unlink(extraido), add = TRUE)
  for (i in seq_len(nrow(textos))) {
    zip_entrada_comprimida(fuente, textos[i, ], extraido)
    # Solo importan letras y numeros sin acento: asi no hace falta saber en que codificacion esta
    bytes <- readBin(extraido, what = "raw", n = file.size(extraido))
    bytes[bytes < as.raw(0x20) | bytes > as.raw(0x7e)] <- as.raw(0x20)
    texto <- paste0(gsub("[^a-z0-9]+", " ", tolower(rawToChar(bytes))), " ")
    hallado <- regmatches(texto, regexec("escala 1 50 ?000 (20[0-9]{2}) ", texto))[[1]]
    if (length(hallado) > 0) {
      return(as.integer(hallado[2]))
    }
  }
  NA_integer_
}

# Comprueba que un archivo por entidad sea de la edicion pedida: el INEGI los publica en una direccion
# fija, que usa despues para la siguiente (regla D-13). Si mide lo que dice el registro (`bytes`), es el
# mismo archivo. Si no, la edicion se lee en sus metadatos: asi solo se pide un tramo mas cuando hace
# falta, porque ese servidor corta la conexion si recibe muchas solicitudes seguidas.
topo_comprobar_edicion <- function(fuente, capa, edicion, bytes = NA) {
  if (isTRUE(fuente$tamano == bytes)) {
    return(invisible(edicion$year))
  }
  year <- topo_year_metadatos(fuente)
  if (is.na(year)) {
    detener(
      "El archivo ", fuente$nombre, " no tiene la estructura esperada: sus metadatos no dicen de qu\u00e9 edici\u00f3n ",
      "es. Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  if (year != edicion$year) {
    limites <- topo_limites()
    detener(
      "El INEGI cambi\u00f3 los archivos por entidad: los que publica ahora son de la edici\u00f3n de ", year,
      ", y pediste la de ", edicion$year, ".",
      if (capa$bytes_capa <= limites[["excesiva"]]) {
        paste0(" La capa de todo el pa\u00eds sigue disponible: ", topo_llamada(
          edicion$year, capa$capa, estado = if (capa$bytes_capa > limites[["grande"]]) "nacional", escala = edicion$escala
        ), ".")
      },
      registro_sello()
    )
  }
  invisible(year)
}

# Segundos que hay que esperar entre una solicitud y otra: uno si se piden mas de cinco entidades. El servidor
# que tiene sus archivos deja de atender a quien le hace muchas seguidas: el 1 de enero de 2027, despues de
# unas setenta en poco mas de un minuto, rechazo las conexiones de esa red durante mas de 45 minutos.
topo_espera <- function(entidades) {
  if (entidades > 5) min(inegi_opcion("importinegi.espera", 2, 0), 1) else 0
}
topo_pausa <- function(entidades) {
  Sys.sleep(topo_espera(entidades))
}

# Zip locales de la capa de varias entidades, con la clave de cada una como nombre. Las entidades sin
# ningun objeto de ese tipo no traen la capa: se dice, y si no la trae ninguna, es un error.
topo_paquetes_entidades <- function(capa, edicion, claves) {
  archivos <- topo_entidades(edicion)
  archivos <- archivos[match(claves, archivos$entidad), ]
  if (anyNA(archivos$entidad)) {
    detener(
      "El registro de bases de datos no tiene el archivo de ",
      marcogeo_lista_entidades(claves[is.na(archivos$entidad)]), " de la edici\u00f3n ", edicion$year, "."
    )
  }
  destinos <- stats::setNames(topo_destino(edicion, claves, capa$capa), claves)
  guardados <- topo_guardado(destinos)
  que <- paste0("la capa ", comillas(capa$capa), " de ")
  if (any(guardados)) {
    message("Usando la copia local de ", que, dcah_lugares(claves[guardados]), topo_origen(edicion), ".")
  }
  faltan <- which(!guardados)
  if (length(faltan) > 3) {
    message(
      "Buscando ", que, "las ", length(faltan), " entidades en los archivos del INEGI",
      if (topo_espera(length(faltan)) > 0) ", con una pausa entre una y otra", " ..."
    )
  }
  fuentes <- partes <- vector("list", length(claves))
  for (i in faltan) {
    if (i != faltan[1]) {
      topo_pausa(length(faltan))
    }
    completo <- topo_ruta_local(paste0("topo_", edicion$year, "_", claves[i], ".zip"))
    fuentes[[i]] <- topo_fuente(archivos$ruta[i], archivos$bytes[i], completo)
    tryCatch(
      topo_comprobar_edicion(fuentes[[i]], capa, edicion, archivos$bytes[i]),
      error = function(e) {
        # Si se descargo completo, no se conserva con el nombre de una edicion que no es la suya
        unlink(completo)
        stop(e)
      }
    )
    partes[i] <- list(topo_ubicar(fuentes[[i]], capa$capa))
  }
  sin_capa <- !guardados & vapply(partes, is.null, logical(1))
  if (any(sin_capa)) {
    lugares <- dcah_lugares(claves[sin_capa])
    if (all(sin_capa)) {
      detener(
        "La capa ", comillas(capa$capa), " no tiene ning\u00fan objeto en ", lugares, topo_origen(edicion),
        ": el INEGI no la incluye en ", if (sum(sin_capa) == 1) "su archivo." else "sus archivos."
      )
    }
    message(
      "La capa ", comillas(capa$capa), " no tiene ning\u00fan objeto en ", lugares, ": se devuelve la de las dem\u00e1s."
    )
  }
  # Juntas pueden pesar tanto como la capa de todo el pais que no se ofrece
  pesos <- ifelse(guardados, file.size(destinos), vapply(partes, function(x) sum(x$comprimido), numeric(1)))
  if (sum(pesos) > topo_limites()[["excesiva"]]) {
    detener(
      "La capa ", comillas(capa$capa), " de esas ", sum(!sin_capa), " entidades pesa ", tamano_texto(sum(pesos)),
      " y no se descarga completa. Pide menos entidades a la vez."
    )
  }
  faltan <- faltan[!sin_capa[faltan]]
  if (length(faltan) > 0) {
    sumar <- function(columna) sum(vapply(partes[faltan], function(x) sum(x[[columna]]), numeric(1)))
    topo_avisar_descarga(
      paste0(que, dcah_lugares(claves[faltan])), edicion, sumar("comprimido"), sumar("tamano")
    )
    for (i in faltan) {
      topo_pausa(length(faltan))
      topo_empacar(
        fuentes[[i]], partes[[i]], destinos[[i]], listas = sum(faltan < i), progreso = length(faltan) == 1
      )
    }
  }
  destinos[!sin_capa]
}

# Lectura ---------------------------------------------------------------------------------------

# Lee la capa de un zip local. El INEGI no declara de la misma manera la codificacion del texto en
# todas las ediciones: lo resuelve marcogeo_leer().
topo_leer <- function(paquete, nombre) {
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

# Mensajes al terminar ------------------------------------------------------------------------------

topo_numero <- function(n) {
  format(n, big.mark = ",", decimal.mark = ".", scientific = FALSE)
}

# Lo que se unio para devolver una sola capa (reglas R-6 y A-11), o NULL. `capa` es su fila en el registro.
topo_mensaje_union <- function(paquetes, nacional, capa) {
  n <- length(paquetes)
  if (n < 2) {
    return(NULL)
  }
  if (nacional) {
    archivos <- comillas(topo_archivos(capa))
    return(paste0(
      "El INEGI publica la capa ", comillas(capa$capa), " en ", n, " archivos, de ", archivos[1], " a ", archivos[n],
      ": sig_topo() los une en una sola."
    ))
  }
  paste0(
    "Se unieron ", n, " entidades en una sola capa. Lo que cruza un l\u00edmite estatal viene cortado: cada parte es una ",
    "fila, con el mismo `ID`."
  )
}

# Columnas que juntas son la clave de la localidad, o NULL. La de la entidad cambia con la edicion.
topo_clave_localidad <- function(datos) {
  entidad <- intersect(c("CVE_ENT", "CVE_EDO"), names(datos))[1]
  columnas <- c(entidad, "CVE_MUN", "CVE_LOC")
  if (anyNA(columnas) || !all(columnas %in% names(datos))) NULL else columnas
}

# Aviso de las localidades que repiten su poblacion en cada uno de sus poligonos (decision del autor,
# 1-ene-2027); NULL si la capa no trae poblacion o no la repite. Sale de los datos, y no de una lista de
# capas, para que deje de salir si el INEGI lo corrige. En los puntos tambien se repite alguna, pero son
# menos de 1 de cada 1,000.
topo_mensaje_poblacion <- function(datos) {
  columnas <- topo_clave_localidad(datos)
  poligonos <- as.character(unique(sf::st_geometry_type(datos))) %in% c("POLYGON", "MULTIPOLYGON")
  if (is.null(columnas) || !"NUM_HAB" %in% names(datos) || !all(poligonos)) {
    return(NULL)
  }
  tabla <- sf::st_drop_geometry(datos)
  habitantes <- suppressWarnings(as.numeric(tabla$NUM_HAB))
  # Unos cuantos poligonos no traen la clave de su localidad
  sin_clave <- Reduce(`|`, lapply(tabla[columnas], function(x) is.na(x) | x %in% "N/D"))
  clave <- do.call(paste, unname(as.list(tabla[columnas])))
  repetidas <- duplicated(clave) & !sin_clave & !is.na(habitantes) & habitantes > 0
  if (!any(repetidas)) {
    return(NULL)
  }
  paste0(
    "No sumes `NUM_HAB`: cada pol\u00edgono trae la poblaci\u00f3n de toda su localidad, y en ", topo_numero(sum(repetidas)),
    if (sum(repetidas) == 1) " se repite la de otro" else " se repite la de otros", ". Un `0` no siempre significa que ",
    "no viva nadie: ver ?sig_topo."
  )
}

# Motor de sig_topo(). Devuelve siempre una sola capa, un objeto de clase sf, con los nombres de las
# columnas en mayusculas y la de geometria llamada GEOMETRY. Al terminar dice en mensajes que se unio,
# si la poblacion se repite y cual es su proyeccion cartografica.
topo_obtener <- function(year, capa, estado = NULL, escala = 50000) {
  edicion <- topo_edicion(year, topo_escala(escala))
  capa <- topo_capa(capa, edicion, estado)
  claves <- topo_claves(estado, capa, edicion)
  requiere_paquete("sf")
  nacional <- identical(claves, "00")
  paquetes <- if (nacional) {
    topo_paquetes_nacional(capa, edicion)
  } else {
    topo_paquetes_entidades(capa, edicion, claves)
  }
  nombre <- comillas(capa$capa)
  partes <- lapply(seq_along(paquetes), function(i) {
    topo_leer(paquetes[[i]], if (nacional) nombre else paste(nombre, "de", dcah_lugares(names(paquetes)[i])))
  })
  datos <- nombrar_geometria(marcogeo_combinar(partes))
  archivos <- topo_entidades(edicion)
  attr(datos, "fuente") <- inegi_url(
    if (nacional) edicion$ruta else archivos$ruta[match(names(paquetes), archivos$entidad)]
  )
  for (aviso in c(topo_mensaje_union(paquetes, nacional, capa), topo_mensaje_poblacion(datos))) {
    message(aviso)
  }
  message(crs_mensaje(datos) %||% paste0(
    "El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella. ",
    "La secci\u00f3n \"Proyecci\u00f3n cartogr\u00e1fica\" de ?sig_topo dice cu\u00e1l es."
  ))
  datos
}

# Consulta ------------------------------------------------------------------------------------------

# Ediciones de Topografia para bases_importinegi(): una fila por edicion y escala. El tamaño es el de
# todas sus capas, no el del zip.
topo_bases <- function() {
  ediciones <- topo_ediciones()
  ediciones <- ediciones[order(ediciones$year, ediciones$escala), ]
  filas <- lapply(seq_len(nrow(ediciones)), function(i) {
    edicion <- ediciones[i, ]
    capas <- topo_capas(edicion)
    data.frame(
      proyecto = "sig_topo",
      year = edicion$year,
      modulo = NA_character_,
      base = topo_nombrar_escala(edicion$escala),
      descripcion = edicion$titulo,
      tablas = paste(capas$capa, collapse = ", "),
      cobertura = if (nrow(topo_entidades(edicion)) > 0) "nacional y por entidad" else "nacional",
      formato = edicion$formato,
      tamano_mb = round(sumar_bytes(capas$bytes_capa) / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
