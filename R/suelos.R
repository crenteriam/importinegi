# Suelos (SUE): series, capas, descarga y lectura ---------------------------------------
#
# El INEGI publica los suelos del pais a escala 1:250 000 por series y, aparte, la
# erosion del suelo. Cada serie reune trabajos de varios años y se pide con el primero
# (decision del autor, 28-dic-2026). Las series y sus capas estan en las tablas
# `suelos_ediciones` y `suelos_capas` del registro (ver suelos-registro.R).
#
#   Serie I. Solo los perfiles: los poligonos a esta escala se publican por carta.
#   Series II y III. Los poligonos de suelo y los perfiles.
#   Erosion. Los poligonos y los sitios donde se verifico en campo.
#
# Los archivos de cada capa estan comprimidos por separado, y se descargan solo los de la
# que se pide, con solicitudes parciales (ver "Fuentes" en utils-zip-remoto.R). En los
# perfiles de la serie II son 1 de los 1,277 MB del zip, que trae ademas 1,872 fotografias.
#
# La funcion devuelve cada capa como la publica el INEGI. Conserva los ceros que escribe
# donde no hizo una medicion (decision del autor, 28-dic-2026) y no completa las columnas de
# la erosion que vienen vacias: avisa de las dos cosas. Pasa a mayusculas los nombres de las
# columnas, convierte en NA el texto "NULL" y las marcas de usyv_marcas(), y no equipara la
# clasificacion de una serie con la de otra.

# Series y capas ---------------------------------------------------------------------------

# Vocabulario de `capa`, en el orden en que se presentan. Son nombres del paquete,
# iguales en todas las series.
suelos_vocabulario <- function() {
  c("suelos", "perfiles", "erosion", "sitios_erosion")
}

# Una fila por serie, de la mas antigua a la mas reciente.
suelos_ediciones <- function() {
  ediciones <- registro_tabla("suelos_ediciones")
  ediciones <- ediciones[registro_se_lee("sig_suelos", ediciones$year), , drop = FALSE]
  ediciones <- ediciones[order(ediciones$year), ]
  rownames(ediciones) <- NULL
  ediciones
}

# Capas de todas las series que ofrece esta version, en el orden del vocabulario.
suelos_capas <- function() {
  capas <- registro_tabla("suelos_capas")
  capas <- capas[capas$capa %in% suelos_vocabulario() & capas$year %in% suelos_ediciones()$year, , drop = FALSE]
  capas <- capas[order(capas$year, match(capas$capa, suelos_vocabulario())), ]
  rownames(capas) <- NULL
  capas
}

# Como se nombran unas series en los mensajes: "2013 (serie III)", "2008 (erosión)".
suelos_nombrar <- function(years) {
  ediciones <- suelos_ediciones()
  textos <- paste0(years, " (", ediciones$base[match(years, ediciones$year)], ")")
  n <- length(textos)
  if (n == 1) textos else paste(paste(textos[-n], collapse = ", "), "y", textos[n])
}

# Lista de las capas de una serie para los mensajes, con el tamaño de cada una.
suelos_lista_capas <- function(year) {
  capas <- suelos_capas()
  capas <- capas[capas$year == year, ]
  tamanos <- vapply(capas$bytes_capa, tamano_texto, character(1))
  paste0("Capas de ", suelos_nombrar(year), ": ", paste0("\"", capas$capa, "\" (", tamanos, ")", collapse = ", "), ".")
}

# Validacion ---------------------------------------------------------------------------------

# Nota del error de `year` cuando el año esta dentro del periodo de una serie o es la
# edicion de alguna de sus capas en el catalogo del INEGI.
suelos_nota_year <- function(numero) {
  ediciones <- suelos_ediciones()
  dentro <- ediciones[ediciones$year < numero & numero <= ediciones$hasta, ]
  if (nrow(dentro) > 0) {
    return(paste0(
      "El periodo de la ", dentro$base, " va de ", dentro$year, " a ", dentro$hasta,
      " y se pide con su primer a\u00f1o: `year = ", dentro$year, "`. ", collapse = ""
    ))
  }
  publicadas <- suelos_capas()
  publicadas <- unique(publicadas$year[publicadas$edicion == numero])
  if (length(publicadas) == 0) {
    return("")
  }
  paste0(
    "En el cat\u00e1logo del INEGI, ", numero, " es la edici\u00f3n de capas que se piden con el primer a\u00f1o de su ",
    "periodo: ", suelos_nombrar(publicadas), ". "
  )
}

# Año de la serie que nombra `year` cuando no es un año, sino su numero (3, "III",
# "serie III") o su nombre ("erosión"), o NA.
suelos_year_de_serie <- function(year) {
  if (length(year) != 1 || is.na(year) || !(is.numeric(year) || is.character(year))) {
    return(NA_integer_)
  }
  texto <- sub("^serie +", "", normalizar_texto(year))
  if (grepl("^[0-9]{1,2}$", texto) && as.integer(texto) > 0) {
    texto <- tolower(as.character(utils::as.roman(as.integer(texto))))
  }
  ediciones <- suelos_ediciones()
  ediciones$year[match(texto, sub("^serie +", "", normalizar_texto(ediciones$base)))]
}

# Capa del vocabulario que nombra un texto, sin distinguir mayusculas, acentos,
# espacios ni guiones bajos, o NA.
suelos_reconocer_capa <- function(texto) {
  if (!is.character(texto) || length(texto) != 1 || is.na(texto)) {
    return(NA_character_)
  }
  vocabulario <- suelos_vocabulario()
  vocabulario[match(rnc_normalizar(texto), rnc_normalizar(vocabulario))]
}

# Fila de la serie que corresponde a `year`.
suelos_edicion <- function(year) {
  ediciones <- suelos_ediciones()
  cierre <- " Son el primer a\u00f1o del periodo de cada serie."
  disponibles <- paste0("A\u00f1os disponibles en sig_suelos(): ", enumerar(ediciones$year), ".", cierre)
  capa <- suelos_reconocer_capa(year)
  if (!is.na(capa)) {
    propios <- suelos_capas()
    detener(
      "`year = ", comillas(year), "` no es un a\u00f1o. Si es la capa, va en `capa`: sig_suelos(",
      max(propios$year[propios$capa == capa]), ", \"", capa, "\"). ", disponibles
    )
  }
  de_serie <- suelos_year_de_serie(year)
  if (!is.na(de_serie)) {
    detener(
      "`year = ", comillas(year), "` no es un a\u00f1o. La ", ediciones$base[ediciones$year == de_serie],
      " se pide con el primer a\u00f1o de su periodo: `year = ", de_serie, "`. ", disponibles
    )
  }
  numero <- validar_year(year, ediciones$year, "sig_suelos", nota = suelos_nota_year, cierre = cierre)
  ediciones[ediciones$year == numero, ]
}

# Valida `capa` y devuelve su fila en el registro.
suelos_capa <- function(capa, edicion) {
  year <- edicion$year
  propias <- suelos_lista_capas(year)
  if (is.null(capa)) {
    detener("Debes indicar la capa en `capa`. ", propias)
  }
  validar_escalar(capa, "capa")
  if (!is.character(capa)) {
    detener("`capa` debe ser el nombre de una capa, entre comillas (por ejemplo, \"perfiles\"). ", propias)
  }
  elegida <- suelos_reconocer_capa(capa)
  if (is.na(elegida)) {
    detener("`capa = ", comillas(capa), "` no es una opci\u00f3n v\u00e1lida. ", propias)
  }
  capas <- suelos_capas()
  con_ella <- capas$year[capas$capa == elegida]
  if (!year %in% con_ella) {
    detener(
      suelos_nombrar(year), " no tiene la capa \"", elegida, "\", que est\u00e1 en ", suelos_nombrar(con_ella), ". ",
      if (elegida == "suelos" && year < min(con_ella)) {
        "El INEGI publica los pol\u00edgonos de esa serie solo por carta, no de todo el pa\u00eds. "
      },
      propias
    )
  }
  capas[capas$year == year & capas$capa == elegida, ]
}

# Descarga -----------------------------------------------------------------------------------

# Carpeta donde se guardan las descargas: la copia local del usuario si la activo
# (opcion importinegi.cache) o, si no, una carpeta temporal que dura la sesion de R.
# Asi, pedir otra vez una capa no repite la descarga.
suelos_ruta_local <- function(nombre) {
  carpeta <- if (inegi_cache()) {
    file.path(inegi_cache_dir(), "suelos")
  } else {
    file.path(tempdir(), "importinegi", "suelos")
  }
  file.path(carpeta, nombre)
}

# Zip local con los archivos de una capa ("perfiles.shp", "perfiles.dbf"...). Si no se
# tiene, se arma con esos archivos, que se descargan del producto del INEGI sin
# descargar el resto. Si el servidor no atiende las solicitudes parciales, el producto se
# descarga completo, con un aviso, y se conserva (D-7).
suelos_paquete <- function(capa, edicion) {
  nombre <- paste0(comillas(capa$capa), " de Suelos (", edicion$base, ", ", edicion$year, " a ", edicion$hasta, ")")
  destino <- suelos_ruta_local(paste0("suelos_", capa$year, "_", capa$capa, ".zip"))
  if (file.exists(destino) && zip_completo(destino)) {
    message("Usando la copia local de la capa ", nombre, ".")
    return(destino)
  }
  url <- inegi_url(capa$ruta)
  completo <- suelos_ruta_local(basename(url))
  if (file.exists(completo) && zip_completo(completo)) {
    message("Usando la copia local de ", basename(url), ".")
    fuente <- zip_fuente_local(completo)
  } else {
    fuente <- zip_fuente_remota(url, completo, tamano_texto(capa$bytes))
  }
  partes <- usyv_archivos_capa(zip_fuente_indice(fuente), capa$archivo)
  completa <- !is.null(partes) && !anyDuplicated(partes$extension) &&
    all(c("shp", "shx", "dbf") %in% partes$extension)
  if (!completa) {
    detener(
      "El archivo ", basename(url), " no tiene la estructura esperada: no contiene completa la capa ",
      comillas(capa$capa), ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  if (identical(fuente$tipo, "remota")) {
    bytes <- sum(partes$comprimido)
    if (bytes > rnc_limite_aviso()) {
      message(
        "La capa pesa ", tamano_texto(bytes), " y ocupa ", tamano_texto(sum(partes$tamano)),
        " en el disco mientras se lee: la descarga y la lectura pueden tardar varios minutos."
      )
    }
    message(
      "Descargando la capa ", nombre, ": ", tamano_texto(bytes), " (es una parte de ", fuente$nombre, ") ..."
    )
  }
  zip_fuente_empacar(fuente, partes, paste0(capa$capa, ".", partes$extension), destino, progreso = TRUE)
  destino
}

# Lectura ------------------------------------------------------------------------------------

# Lee una capa. Si el archivo no declara su proyeccion cartografica, le asigna la del
# registro, sin transformar las coordenadas, y `asignada` lo dice.
#
# No la declaran dos: los perfiles de la serie I, en NAD27, y los suelos de la serie II,
# en ITRF92. Los metadatos del INEGI dicen cual es, y se comprobo con las coordenadas de
# las otras series.
suelos_leer <- function(capa, edicion) {
  paquete <- suelos_paquete(capa, edicion)
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  extraido <- tryCatch(zip_extraer_completo(paquete, carpeta), error = function(e) e)
  if (inherits(extraido, "error")) {
    # Una copia dañada no debe quedarse: la siguiente llamada la descarga otra vez
    unlink(paquete)
    detener(
      "La capa ", comillas(capa$capa), " de ", capa$year, " lleg\u00f3 incompleta o da\u00f1ada (",
      sub("[.]$", "", conditionMessage(extraido)), "). Intenta de nuevo."
    )
  }
  datos <- marcogeo_leer(file.path(carpeta, paste0(capa$capa, ".shp")), marcas = c("NULL", usyv_marcas()))
  asignada <- is.na(sf::st_crs(datos)) && nzchar(capa$proyeccion)
  if (asignada) {
    sf::st_crs(datos) <- capa$proyeccion
  }
  datos <- nombrar_geometria(nombres_en_mayusculas(datos))
  # En los perfiles, la columna del sodio se llama NA. Es una palabra reservada, y sf le
  # agrega un punto en la serie II, donde el INEGI la escribe con mayusculas
  datos <- poner_nombres(datos, replace(names(datos), names(datos) == "NA.", "NA"))
  list(datos = datos, asignada = asignada)
}

# Mensajes al terminar -------------------------------------------------------------------------
#
# Los tres salen de los datos y no de una lista de series, para que sirvan tambien en las
# que siguen. Devuelven NULL si la capa no trae las columnas que necesitan o si no hay
# nada que decir.

# Numero de filas, para los mensajes. `decimal.mark` evita una advertencia de R en las
# sesiones que usan la coma decimal (options(OutDec = ",")).
suelos_numero <- function(n) {
  format(n, big.mark = ",", decimal.mark = ".")
}

# TRUE si una capa tiene esas columnas y todas son de numeros.
suelos_tiene_numeros <- function(datos, columnas) {
  all(columnas %in% names(datos)) &&
    all(vapply(columnas, function(columna) is.numeric(datos[[columna]]), logical(1)))
}

# El INEGI escribe 0 donde no hizo una medicion, y no hay una columna que lo diga. En los
# perfiles se reconoce porque el pH, que no puede ser 0, lo es; en los sitios de erosion,
# que no traen pH, porque la arcilla, el limo y la arena suman 0.
suelos_mensaje_ceros <- function(datos) {
  if (suelos_tiene_numeros(datos, "PH")) {
    sin_medir <- sum(datos$PH == 0, na.rm = TRUE)
    partes <- c("horizontes", "el pH en 0")
  } else if (suelos_tiene_numeros(datos, c("R", "L", "A", "CO"))) {
    sin_medir <- sum(datos$R + datos$L + datos$A == 0, na.rm = TRUE)
    partes <- c("sitios", "en 0 la arcilla, el limo y la arena")
  } else {
    return(NULL)
  }
  if (sin_medir == 0) {
    return(NULL)
  }
  uno <- sin_medir == 1
  paste0(
    "El INEGI escribe 0 donde no hizo la medici\u00f3n: ", suelos_numero(sin_medir), " de los ",
    suelos_numero(nrow(datos)), " ", partes[1], if (uno) " trae " else " traen ", partes[2], ". ",
    if (uno) "Qu\u00edtalo" else "Qu\u00edtalos", " antes de calcular promedios: ver ?sig_suelos."
  )
}

# En los perfiles de la serie II, el 999 es otra marca: en el limite inferior del ultimo
# horizonte de un perfil y en la textura. Los diccionarios del INEGI no la definen.
suelos_mensaje_999 <- function(datos) {
  if (!suelos_tiene_numeros(datos, c("LIM_INF", "R"))) {
    return(NULL)
  }
  cuantos <- c(sum(datos$LIM_INF == 999, na.rm = TRUE), sum(datos$R == 999, na.rm = TRUE))
  lugares <- c("el l\u00edmite inferior", "la textura")[cuantos > 0]
  cuantos <- cuantos[cuantos > 0]
  if (length(cuantos) == 0) {
    return(NULL)
  }
  # La unidad se dice una sola vez
  unidad <- c(if (cuantos[1] == 1) " horizonte" else " horizontes", "")[seq_along(cuantos)]
  paste0(
    "El n\u00famero 999 tampoco es una medici\u00f3n: est\u00e1 ",
    paste0("en ", lugares, " de ", vapply(cuantos, suelos_numero, character(1)), unidad, collapse = " y "), "."
  )
}

# TRUE en las claves de las unidades con erosion: tipo (H, E o A), forma (L, S, C, M, D u
# O) y grado (1 a 4). Las demas son agua (H2O), ciudades (AH, ZU), arena (ZA), otros
# paises (PE), sin erosion evidente (SE) y sin dato (N/D).
suelos_con_erosion <- function(claves) {
  grepl("^(H[LSC][1-4]|E[MDO]|A($|[+]))", claves)
}

# En la capa de erosion, las columnas que describen la unidad vienen vacias en una de
# cada cinco: el INEGI no las lleno en las de erosion en surcos ni en la mayoria de las
# de grado fuerte y extremo. La clave esta completa.
suelos_mensaje_erosion <- function(datos) {
  if (!all(c("C_UNI_ERO", "T_ERO_D") %in% names(datos))) {
    return(NULL)
  }
  con_erosion <- suelos_con_erosion(datos$C_UNI_ERO)
  vacias <- sum(con_erosion & is.na(datos$T_ERO_D))
  if (vacias == 0) {
    return(NULL)
  }
  paste0(
    "En ", suelos_numero(vacias), " de los ", suelos_numero(sum(con_erosion)),
    " pol\u00edgonos con erosi\u00f3n, el INEGI dej\u00f3 vac\u00edas las columnas con el tipo, la forma y el grado. Usa ",
    "la clave `C_UNI_ERO`, que est\u00e1 completa: ver ?sig_suelos."
  )
}

# Texto del mensaje final, que describe la proyeccion cartografica de la capa.
suelos_mensaje_proyeccion <- function(datos, asignada) {
  mensaje <- crs_mensaje(datos) %||%
    "El archivo del INEGI no declara la proyecci\u00f3n cartogr\u00e1fica de esta capa: se devuelve sin ella."
  if (asignada) {
    mensaje <- paste0(
      "El archivo no declara su proyecci\u00f3n cartogr\u00e1fica: se asign\u00f3 la que indican los metadatos del ",
      "INEGI, ", sub("^[^:]*: ", "", mensaje)
    )
  }
  mensaje
}

# Motor de sig_suelos(). Devuelve siempre una sola capa, un objeto de clase sf, con los
# nombres de las columnas en mayusculas y la de geometria llamada GEOMETRY.
suelos_obtener <- function(year, capa) {
  edicion <- suelos_edicion(year)
  capa <- suelos_capa(capa, edicion)
  requiere_paquete("sf")
  leida <- suelos_leer(capa, edicion)
  datos <- leida$datos
  attr(datos, "fuente") <- inegi_url(capa$ruta)
  avisos <- c(
    suelos_mensaje_ceros(datos), suelos_mensaje_999(datos), suelos_mensaje_erosion(datos),
    suelos_mensaje_proyeccion(datos, leida$asignada)
  )
  for (aviso in avisos) {
    message(aviso)
  }
  datos
}

# Consulta --------------------------------------------------------------------------------------

# Series de Suelos para bases_importinegi(): una fila por serie, con sus capas en `tablas`.
# El tamaño es el de las capas y no el de los zip: el de los perfiles de la serie II trae
# 1.2 GB de fotografias que la funcion no descarga.
suelos_bases <- function() {
  ediciones <- suelos_ediciones()
  capas <- suelos_capas()
  filas <- lapply(seq_len(nrow(ediciones)), function(i) {
    edicion <- ediciones[i, ]
    propias <- capas[capas$year == edicion$year, ]
    data.frame(
      proyecto = "sig_suelos",
      year = edicion$year,
      modulo = NA_character_,
      base = edicion$base,
      descripcion = edicion$titulo,
      tablas = paste(propias$capa, collapse = ", "),
      cobertura = "nacional",
      formato = edicion$formato,
      tamano_mb = round(sumar_bytes(propias$bytes_capa) / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}
