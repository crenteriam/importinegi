# Directorio Estadistico Nacional de Unidades Economicas (DENUE) -----------------
#
# Lo comun a denue_tablas() y denue_mapas(). El DENUE no es una encuesta ni un
# censo: es un directorio, con un establecimiento por fila. El INEGI lo publica
# completo una o dos veces al año. Cada edicion esta en CSV y en SHP, con los
# mismos establecimientos y los mismos valores: denue_tablas() lee los CSV y
# denue_mapas(), los SHP (lo que solo usa la capa esta en R/denue_mapas.R).
#
# La forma se reviso el 25 de diciembre de 2026 en los 1 356 zip de cada formato,
# de 26 ediciones: el indice, el encabezado y una muestra de filas o la
# geometria. Completos, Aguascalientes en todas las ediciones, Colima en once y la
# actividad 55 en veintiuna (el SHP contra el CSV) y otros 33 archivos.
#
#   - Cada edicion se publica en dos cortes con los mismos establecimientos: un
#     archivo por entidad y, desde 2015, uno por actividad con todo el pais. Con
#     `actividad` se descarga el corte que pesa menos (denue_elegir_archivos()).
#   - El registro dice que ediciones hay, donde estan sus archivos y, en la tabla
#     `denue_ediciones`, el mes y el clasificador de cada una. Aqui solo esta como
#     se leen (regla D-11): una edicion nueva, con la forma de la ultima, se puede
#     pedir sin cambiar el codigo.
#   - La edicion mas reciente esta en una direccion sin fecha, que el INEGI
#     vuelve a usar con la siguiente (denue_descargar()).
#   - Los nombres de las columnas cambian entre ediciones, y a veces dentro de
#     una (denue_renombrar()). Las claves de 23 archivos perdieron los ceros a la
#     izquierda (denue_limpiar()).

# Archivos y ediciones en el registro ----------------------------------------------

# Expresiones del DENUE en el registro (patrones.csv, en data-raw): "titulo" lee la
# edicion en el titulo de un archivo por entidad; "archivo" lee en la ruta de
# cualquiera su carpeta, su nombre y su clave, y "direccion" es la direccion con la
# fecha de la edicion, que tiene la misma forma desde 2016.
denue_patron <- function(uso) {
  patrones <- registro_tabla("patrones")
  patrones$patron[patrones$clave == paste0("denue_", uso)]
}

# Archivos del DENUE en el registro, una fila por archivo y formato:
# `edicion`, como la nombra el INEGI ("2026/11", o "2010" si solo da el año);
# `corte` ("entidad" o "actividad"); `clave`, la de la entidad ("15") o la de la
# actividad ("46111", "31-33"); `parte`, en los que el INEGI divide en dos;
# `desde` y `hasta`, las clases de actividad que abarca un archivo por
# actividad; `url`, la direccion con la fecha de la edicion, y `url_vigente`, la
# direccion sin fecha de la edicion mas reciente (NA en las demas).
#
# La edicion de un archivo por entidad es su titulo. El titulo de uno por
# actividad es el de la actividad: su edicion se toma de la carpeta. Los archivos
# de la edicion mas reciente no tienen carpeta, y el de Jalisco de mayo de 2024
# tampoco, porque el listado del INEGI lo enlaza por error con el de la mas
# reciente. Para los dos se arma la direccion con fecha ("2024_05/denue_14_0524"):
# la de Jalisco existe, y las de la edicion mas reciente existiran cuando el INEGI
# publique otra.
denue_archivos <- function() {
  registro <- registro_inegi()
  filas <- registro[registro$proyecto %in% "denue" & registro$formato %in% c("csv", "shp"), , drop = FALSE]
  if (nrow(filas) > 0) {
    partes <- registro_partes(as.character(filas$ruta), denue_patron("archivo"))
    conocidas <- !is.na(partes$archivo)
    filas <- filas[conocidas, , drop = FALSE]
    partes <- partes[conocidas, , drop = FALSE]
  }
  if (nrow(filas) == 0) {
    return(data.frame(
      edicion = character(), formato = character(), corte = character(), clave = character(), parte = integer(),
      desde = integer(), hasta = integer(), tamano = character(), bytes = numeric(), url = character(),
      url_vigente = character(), stringsAsFactors = FALSE
    ))
  }
  sin_carpeta <- !nzchar(partes$carpeta)
  edicion <- registro_partes(as.character(filas$titulo), denue_patron("titulo"))$edicion
  de_entidad <- !is.na(edicion)
  edicion[!de_entidad] <- sub("_", "/", partes$carpeta[!de_entidad], fixed = TRUE)
  vigente <- max("", edicion[de_entidad & sin_carpeta])
  edicion[!de_entidad & sin_carpeta] <- vigente
  publicada <- registro_url(filas)
  fechada <- publicada
  for (i in which(sin_carpeta)) {
    fechada[i] <- inegi_url(registro_llenar(
      denue_patron("direccion"), year = substr(edicion[i], 1, 4), mes = substr(edicion[i], 6, 7),
      corto = substr(edicion[i], 3, 4), archivo = partes$archivo[i], sufijo = filas$sufijo[i]
    ))
  }
  clase <- function(digitos, relleno) {
    ifelse(de_entidad, NA_integer_, as.integer(substr(paste0(digitos, strrep(relleno, 6)), 1, 6)))
  }
  final <- ifelse(nzchar(partes$final), partes$final, partes$inicio)

  archivos <- data.frame(
    edicion = edicion,
    formato = filas$formato,
    corte = ifelse(de_entidad, "entidad", "actividad"),
    clave = ifelse(nzchar(partes$final), paste0(partes$inicio, "-", partes$final), partes$inicio),
    parte = suppressWarnings(as.integer(partes$parte)),
    desde = clase(partes$inicio, "0"),
    hasta = clase(final, "9"),
    tamano = filas$tamano,
    bytes = filas$bytes,
    url = fechada,
    url_vigente = ifelse(sin_carpeta & edicion == vigente, publicada, NA_character_),
    stringsAsFactors = FALSE
  )
  archivos <- archivos[
    order(archivos$edicion, archivos$formato, archivos$corte, archivos$clave, archivos$parte, method = "radix"), ,
    drop = FALSE
  ]
  archivos <- archivos[!duplicated(archivos$url), , drop = FALSE]
  rownames(archivos) <- NULL
  archivos
}

# Ediciones que se pueden pedir con una de las dos funciones, de la mas antigua a la
# mas reciente: las que estan en la tabla `denue_ediciones` del registro, tienen
# archivos y esta version lee. La tabla da, de cada una, su clave ("2026/11", como
# en denue_archivos()), su año, su mes, su clasificador y, en `omision`, si es la que
# se descarga sin indicar `mes`: la unica de su año o, si el INEGI publica otra
# despues, la primera (regla D-13). En los años que ya tenian dos, ninguna.
#
# El clasificador se anota a mano, despues de comprobarlo con las claves de los
# archivos: el INEGI no lo declara en el listado, y el diccionario de la edicion de
# noviembre de 2026 nombra uno que no es. La edicion de julio de 2013 no esta en la
# tabla, por decision del autor (25-dic-2026): su archivo de la Ciudad de Mexico esta
# incompleto.
denue_catalogo <- function(archivos, funcion = "denue_tablas") {
  tabla <- registro_tabla("denue_ediciones")
  se_lee <- registro_se_lee(funcion, tabla$year, etoe_nombres_mes()[tabla$mes])
  tabla <- tabla[se_lee & tabla$clave %in% archivos$edicion, , drop = FALSE]
  tabla <- tabla[order(tabla$year, tabla$mes), , drop = FALSE]
  rownames(tabla) <- NULL
  tabla
}

# Nombre de una edicion para los mensajes: "noviembre de 2026".
denue_nombre <- function(edicion) {
  paste(etoe_nombres_mes()[edicion$mes], "de", edicion$year)
}

# Sectores del clasificador que tiene el DENUE, segun los archivos por actividad.
denue_sectores <- function(archivos) {
  propios <- archivos[archivos$corte == "actividad", , drop = FALSE]
  unique(unlist(Map(seq, propios$desde %/% 10000L, propios$hasta %/% 10000L)))
}

# El DENUE con la forma de bases_importinegi(): una fila por edicion y funcion.
# `base` es el mes, como se escribe en `mes`; el tamaño es el de los archivos de
# las 32 entidades.
denue_bases <- function() {
  archivos <- denue_archivos()
  formatos <- c(denue_mapas = "shp", denue_tablas = "csv")
  do.call(rbind, lapply(names(formatos), function(funcion) {
    catalogo <- denue_catalogo(archivos, funcion)
    if (nrow(catalogo) == 0) {
      return(NULL)
    }
    bytes <- vapply(catalogo$clave, function(edicion) {
      propios <- denue_candidatos(archivos, edicion, formatos[[funcion]])
      sumar_bytes(propios$bytes[propios$corte == "entidad"])
    }, numeric(1))
    data.frame(
      proyecto = funcion,
      year = catalogo$year,
      modulo = NA_character_,
      base = etoe_nombres_mes()[catalogo$mes],
      descripcion = paste0("Edici\u00f3n de ", denue_nombre(catalogo), ", con el SCIAN ", catalogo$scian),
      tablas = NA_character_,
      cobertura = "por entidad",
      formato = formatos[[funcion]],
      tamano_mb = round(unname(bytes) / 1024^2, 1),
      stringsAsFactors = FALSE
    )
  }))
}

# Validacion de los argumentos --------------------------------------------------------

denue_validar_year <- function(year, catalogo, funcion) {
  validar_year(year, catalogo$year, funcion, nota = function(numero) {
    if (numero > min(catalogo$year) && numero < max(catalogo$year)) {
      paste0("El INEGI no public\u00f3 el DENUE en ", numero, ". ")
    } else {
      ""
    }
  })
}

# Las opciones de `mes` para las ediciones de `filas`, como se escriben.
denue_opciones_mes <- function(filas) {
  paste0("Indica ", paste0("`mes = \"", etoe_nombres_mes()[filas$mes], "\"`", collapse = " o "), ".")
}

# Texto de un valor que parece una clave de actividad ("461110", "31-33"), o NULL.
# `minimo` es el numero de digitos a partir del cual se toma como clave.
denue_es_actividad <- function(valor, sectores, minimo = 2) {
  if (length(valor) != 1 || is.na(valor) || is.logical(valor)) {
    return(NULL)
  }
  texto <- trimws(if (is.numeric(valor)) format(valor, scientific = FALSE, digits = 15) else as.character(valor))
  es_clave <- grepl("^[0-9]{2,6}$", texto) && nchar(texto) >= minimo &&
    as.integer(substr(texto, 1, 2)) %in% sectores
  if (es_clave || texto %in% c("31-33", "48-49")) texto else NULL
}

# Año de un valor que es uno de los clasificadores (2018, "SCIAN 2018"), o NULL.
denue_es_scian <- function(valor, clasificadores) {
  if (length(valor) != 1 || is.na(valor) || is.logical(valor)) {
    return(NULL)
  }
  texto <- sub("^scian *", "", tolower(trimws(as.character(valor))))
  if (texto %in% clasificadores) as.integer(texto) else NULL
}

# Mes de la edicion, con nombre, abreviatura o numero. Devuelve su numero, o NULL
# si no se indico: entonces decide denue_elegir_edicion().
denue_validar_mes <- function(mes, year, catalogo, sectores, funcion = "denue_tablas") {
  if (is.null(mes)) {
    return(NULL)
  }
  propias <- catalogo[catalogo$year == year, , drop = FALSE]
  if (length(mes) != 1 || is.na(mes)) {
    detener("`mes` debe ser un solo valor. ", denue_opciones_mes(propias))
  }
  meses <- etoe_nombres_mes()
  texto <- tolower(trimws(as.character(mes)))
  numero <- if (grepl("^(0?[1-9]|1[0-2])$", texto)) {
    as.integer(texto)
  } else if (texto %in% meses) {
    match(texto, meses)
  } else {
    match(texto, substr(meses, 1, 3))
  }
  if (is.na(numero)) {
    denue_pista_mes(mes, catalogo, sectores)
    detener("`mes = ", comillas(mes), "` no es un mes. ", denue_opciones_mes(propias))
  }
  if (!numero %in% propias$mes) {
    registro_exigir_version(funcion, year, meses[numero])
    if (year == 2013L && numero == 7L) {
      detener(
        "La edici\u00f3n de julio de 2013 no est\u00e1 incluida: su archivo de la Ciudad de M\u00e9xico est\u00e1 incompleto. ",
        "Usa `mes = \"octubre\"`, que tiene el mismo total de establecimientos."
      )
    }
    if (nrow(propias) == 1) {
      detener("El DENUE de ", year, " tiene una sola edici\u00f3n, la de ", meses[propias$mes], ".")
    }
    detener("El DENUE de ", year, " no tiene edici\u00f3n de ", meses[numero], ". ", denue_opciones_mes(propias))
  }
  numero
}

# Se detiene si el valor de `mes` es de otro argumento, y dice de cual (A-10).
denue_pista_mes <- function(mes, catalogo, sectores) {
  scian <- denue_es_scian(mes, catalogo$scian)
  if (!is.null(scian)) {
    detener(
      "`mes = ", comillas(mes), "`: ", scian, " es un clasificador de actividades. Escr\u00edbelo con `scian = ",
      scian, "`."
    )
  }
  actividad <- denue_es_actividad(mes, sectores)
  if (!is.null(actividad)) {
    detener(
      "`mes = ", comillas(mes), "`: ", actividad, " es una clave de actividad. Escr\u00edbela con `actividad = \"",
      actividad, "\"`."
    )
  }
  if (is.character(mes) && !is.null(tryCatch(estado_clave(mes), error = function(e) NULL))) {
    detener(comillas(mes), " es una entidad: escr\u00edbela con `estado = ", comillas(mes), "`.")
  }
  invisible(NULL)
}

# Claves de las entidades pedidas en `estado`; "00" es todo el pais. Sin
# `estado`, Aguascalientes.
denue_claves <- function(estado, sectores) {
  if (is.null(estado)) {
    return("01")
  }
  estados_claves(estado, resolver = function(valor) {
    tryCatch(estado_clave(valor), error = function(e) {
      actividad <- denue_es_actividad(valor, sectores, minimo = 3)
      if (!is.null(actividad)) {
        detener(
          "`estado = ", comillas(valor), "`: ", actividad, " es una clave de actividad. Escr\u00edbela con ",
          "`actividad = \"", actividad, "\"`."
        )
      }
      if (is.character(valor) && normalizar_texto(valor) %in% etoe_nombres_mes()) {
        detener(comillas(valor), " es un mes: escr\u00edbelo con `mes = ", comillas(valor), "`.")
      }
      stop(e)
    })
  })
}

# Claves de actividad pedidas: texto de 2 a 6 digitos, sin repetidas. Los sectores
# que el INEGI escribe con guion se separan en los que reunen.
denue_validar_actividad <- function(actividad, catalogo, sectores) {
  if (is.null(actividad)) {
    return(NULL)
  }
  forma <- paste0(
    "Escribe claves del SCIAN de 2 a 6 d\u00edgitos, por ejemplo `actividad = \"461110\"` o ",
    "`actividad = c(\"61\", \"622\")`."
  )
  if (is.logical(actividad) || is.list(actividad) || length(actividad) == 0 || anyNA(actividad)) {
    detener("`actividad` debe ser una o varias claves de actividad. ", forma)
  }
  texto <- if (is.numeric(actividad)) {
    vapply(actividad, format, character(1), scientific = FALSE, digits = 15)
  } else {
    trimws(as.character(actividad))
  }
  for (valor in texto) {
    scian <- denue_es_scian(valor, catalogo$scian)
    if (!is.null(scian)) {
      detener(
        "`actividad = ", comillas(if (length(actividad) == 1) actividad else valor), "`: ", scian,
        " es un clasificador. Escr\u00edbelo con `scian = ", scian, "`; `actividad` son las claves."
      )
    }
  }
  claves <- unlist(lapply(texto, function(valor) {
    switch(valor, "31-33" = c("31", "32", "33"), "48-49" = c("48", "49"), valor)
  }))
  ajenas <- claves[!grepl("^[0-9]{2,6}$", claves)]
  if (length(ajenas) > 0) {
    detener(
      "`actividad = ", enumerar(ajenas), "` no ", if (length(ajenas) == 1) "es una clave" else "son claves",
      " del SCIAN. ", forma
    )
  }
  ajenas <- claves[!as.integer(substr(claves, 1, 2)) %in% sectores]
  if (length(ajenas) > 0) {
    detener("`actividad = ", enumerar(ajenas), "`: el DENUE no tiene ese sector.")
  }
  unique(claves)
}

# Año del clasificador, o NULL si no se indico. Acepta las mismas formas que
# ce(): 2018, "2018" y "SCIAN 2018".
denue_validar_scian <- function(scian, catalogo, sectores) {
  if (is.null(scian)) {
    return(NULL)
  }
  opciones <- paste0("Opciones: ", etoe_lista(sort(unique(catalogo$scian))), ".")
  if (length(scian) != 1 || is.na(scian)) {
    detener("`scian` debe ser el a\u00f1o del clasificador de actividades (un solo valor). ", opciones)
  }
  elegido <- denue_es_scian(scian, catalogo$scian)
  if (is.null(elegido)) {
    actividad <- denue_es_actividad(scian, sectores)
    if (!is.null(actividad)) {
      detener(
        "`scian = ", comillas(scian), "`: ", actividad, " es una clave de actividad. Escr\u00edbela con ",
        "`actividad = \"", actividad, "\"`; `scian` es el a\u00f1o del clasificador."
      )
    }
    detener("`scian = ", comillas(scian), "` no es una opci\u00f3n v\u00e1lida. ", opciones)
  }
  elegido
}

# La unica edicion que cumple lo que se indico en `year`, `mes` y `scian`. Si quedan
# varias, la que se descarga por omision, con un aviso. Si no hay ninguna, o el año
# no tiene una por omision, se detiene y dice por que.
denue_elegir_edicion <- function(year, mes, scian, catalogo) {
  meses <- etoe_nombres_mes()
  propias <- catalogo[catalogo$year == year, , drop = FALSE]
  quedan <- propias
  if (!is.null(mes)) {
    quedan <- quedan[quedan$mes == mes, , drop = FALSE]
  }
  if (!is.null(scian)) {
    quedan <- quedan[quedan$scian == scian, , drop = FALSE]
  }
  if (nrow(quedan) == 1) {
    return(quedan)
  }
  if (nrow(quedan) == 0) {
    # La edicion existe, con otro clasificador
    usa <- if (!is.null(mes)) {
      paste0("La edici\u00f3n de ", meses[mes], " de ", year, " usa el SCIAN ", propias$scian[propias$mes == mes])
    } else if (length(unique(propias$scian)) == 1) {
      paste0("El DENUE de ", year, " usa el SCIAN ", propias$scian[1])
    } else {
      paste0(
        "El DENUE de ", year, " usa el SCIAN ", etoe_lista(paste0(propias$scian, " (", meses[propias$mes], ")"))
      )
    }
    con_ese <- catalogo[catalogo$scian == scian, , drop = FALSE]
    nombres <- denue_nombre(con_ese)
    detener(
      usa, ", no el ", scian, ". Con el SCIAN ", scian,
      if (length(nombres) == 1) {
        paste0(" est\u00e1 la edici\u00f3n de ", nombres)
      } else {
        paste0(" est\u00e1n las ediciones de ", nombres[1], " a ", nombres[length(nombres)])
      },
      "."
    )
  }
  primera <- which(quedan$omision == "si")
  if (length(primera) == 1) {
    message(
      "No indicaste `mes`: se descarga ", comillas(meses[quedan$mes[primera]]), ", la primera edici\u00f3n de ", year,
      ". Otras ediciones de ese a\u00f1o: ", enumerar(meses[quedan$mes[-primera]]), "."
    )
    return(quedan[primera, ])
  }
  mismo <- length(unique(quedan$scian)) == 1
  cuantas <- c("una", "dos", "tres", "cuatro")[nrow(quedan)]
  detener(
    "En ", year, " el DENUE tiene ", if (is.na(cuantas)) nrow(quedan) else cuantas, " ediciones: ",
    etoe_lista(paste0(meses[quedan$mes], if (!mismo) paste0(" (SCIAN ", quedan$scian, ")"))),
    if (mismo) paste0(", ", if (nrow(quedan) == 2) "las dos" else "todas", " con el SCIAN ", quedan$scian[1]),
    ". ", denue_opciones_mes(quedan)
  )
}

# Seleccion de los archivos ------------------------------------------------------------

# Archivos de una edicion entre los que se elige, en los dos cortes. En la capa,
# los SHP que no se pueden usar ya vienen sustituidos por su CSV.
denue_candidatos <- function(archivos, edicion, formato) {
  propios <- archivos[archivos$edicion == edicion, , drop = FALSE]
  if (formato == "csv") {
    return(propios[propios$formato == "csv", , drop = FALSE])
  }
  denue_sustituir_danados(propios)
}

# Archivos que hay que descargar. `claves` son las entidades ("00" es todo el
# pais) y `actividad`, las claves de actividad o NULL. Los dos cortes de una
# edicion traen los mismos establecimientos: con `actividad` se elige el que pesa
# menos. De 2010 a 2013 solo existe el corte por entidad.
denue_elegir_archivos <- function(candidatos, claves, actividad, edicion) {
  por_entidad <- candidatos[candidatos$corte == "entidad", , drop = FALSE]
  if (!identical(claves, "00")) {
    faltan <- setdiff(claves, por_entidad$clave)
    if (length(faltan) > 0) {
      estados <- inegi_estados()
      detener(
        "El registro de bases de datos (", registro_generado(), ") no incluye los archivos del DENUE de ",
        denue_nombre(edicion), " de ", enumerar(estados$nombre[match(faltan, estados$clave)]),
        ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues."
      )
    }
    por_entidad <- por_entidad[por_entidad$clave %in% claves, , drop = FALSE]
  }
  por_actividad <- candidatos[candidatos$corte == "actividad", , drop = FALSE]
  if (is.null(actividad) || nrow(por_actividad) == 0) {
    return(por_entidad)
  }
  desde <- as.integer(substr(paste0(actividad, "0000"), 1, 6))
  hasta <- as.integer(substr(paste0(actividad, "9999"), 1, 6))
  incluye <- outer(por_actividad$desde, hasta, `<=`) & outer(por_actividad$hasta, desde, `>=`)
  ajenas <- actividad[colSums(incluye) == 0]
  if (length(ajenas) > 0) {
    detener(
      "`actividad = ", enumerar(ajenas), "`: el DENUE de ", denue_nombre(edicion), " no tiene ",
      if (length(ajenas) == 1) "esa actividad." else "esas actividades."
    )
  }
  por_actividad <- por_actividad[rowSums(incluye) > 0, , drop = FALSE]
  if (sumar_bytes(por_actividad$bytes) < sumar_bytes(por_entidad$bytes)) por_actividad else por_entidad
}

# "1 archivo, 6.9 MB" o "33 archivos, 584 MB en total".
denue_peso <- function(archivos) {
  paste0(
    nrow(archivos), if (nrow(archivos) == 1) " archivo, " else " archivos, ", tamano_texto(archivos$bytes),
    if (nrow(archivos) > 1) " en total"
  )
}

# Nombres de las entidades pedidas, para los mensajes.
denue_nombres_estado <- function(claves) {
  if (length(claves) > 5) {
    return("las entidades que pediste")
  }
  estados <- inegi_estados()
  etoe_lista(estados$nombre[match(claves, estados$clave)])
}

# Lo que la funcion dice antes de descargar: la entidad por omision (E-4), la
# edicion con su clasificador y el tamaño (A-6), el archivo de todo el pais del
# que se conservan algunas entidades (X-2) y las anomalias conocidas (A-9).
denue_avisar <- function(seleccion, candidatos, claves, actividad, edicion, sin_estado) {
  if (sin_estado) {
    nacional <- denue_elegir_archivos(candidatos, "00", actividad, edicion)
    message(
      "No indicaste `estado`: se descargan los datos de Aguascalientes. Para todo el pa\u00eds usa ",
      "estado = \"nacional\" (", denue_peso(nacional), ")."
    )
  }
  message("DENUE de ", denue_nombre(edicion), ", con el SCIAN ", edicion$scian, ": ", denue_peso(seleccion), ".")
  if (seleccion$corte[1] == "actividad" && !identical(claves, "00")) {
    por_entidad <- denue_elegir_archivos(candidatos, claves, NULL, edicion)
    message(
      if (nrow(seleccion) == 1) "Es el archivo" else "Son los archivos",
      if (length(actividad) == 1) " de esa actividad" else " de esas actividades", " para todo el pa\u00eds, que ",
      if (nrow(seleccion) == 1) "pesa" else "pesan", " menos que ",
      if (nrow(por_entidad) == 1) "el de la entidad" else "los archivos por entidad", " (",
      tamano_texto(por_entidad$bytes), "): se conservan los establecimientos de ", denue_nombres_estado(claves), "."
    )
  }
  if (any(seleccion$edicion == "2011" & seleccion$corte == "entidad" & seleccion$clave == "32")) {
    message(
      "El archivo de Zacatecas de 2011 que publica el INEGI es el de 2010: se devuelven esos datos, que no traen las ",
      "claves de entidad, municipio y localidad."
    )
  }
  invisible(NULL)
}

# Descarga ----------------------------------------------------------------------------

# Descarga el zip de una fila de denue_archivos(). Devuelve su ruta (`zip`), la
# direccion de donde salio (`url`) y si hay que conservarlo (`conservar`).
# `destino` es NULL o la ruta donde se guarda para reintentar la llamada.
#
# La edicion mas reciente esta en una direccion sin fecha. Cuando el INEGI publica
# otra, mueve la anterior a su direccion con fecha y pone la nueva en la misma
# direccion: asi lo hizo en las cuatro ultimas publicaciones. Por eso se prueba
# primero la direccion con fecha y, si todavia no existe, se usa la otra y se
# comprueba la edicion en los metadatos del zip. Si no es la que se pidio, la
# funcion se detiene: nunca devuelve otra. En la copia local se guarda con su
# fecha, no con el nombre de la direccion que cambia de contenido.
denue_descargar <- function(archivo, destino = NULL) {
  conservar <- !is.null(destino) || inegi_cache()
  local <- destino %||% (if (conservar) ruta_cache(archivo$url))
  descargar <- function(url) {
    inegi_descargar(url, destino = local, tamano = archivo$tamano, cache = conservar)
  }
  resultado <- function(zip, url) list(zip = zip, url = url, conservar = conservar)
  if (is.na(archivo$url_vigente)) {
    return(resultado(descargar(archivo$url), archivo$url))
  }
  if (!is.null(local) && file.exists(local) && zip_completo(local)) {
    return(resultado(descargar(archivo$url), memoria_obtener(paste0("denue:", local)) %||% archivo$url))
  }
  if (denue_publicado(archivo$url)) {
    zip <- tryCatch(descargar(archivo$url), importinegi_no_publicado = function(e) NULL)
    if (!is.null(zip)) {
      return(resultado(zip, archivo$url))
    }
  }
  zip <- descargar(archivo$url_vigente)
  hallada <- denue_edicion_del_zip(zip, archivo$edicion)
  if (!identical(hallada, archivo$edicion)) {
    unlink(zip)
    nombre <- function(edicion) {
      denue_nombre(list(mes = as.integer(substr(edicion, 6, 7)), year = substr(edicion, 1, 4)))
    }
    detener(
      if (is.na(hallada)) {
        paste0("No se pudo comprobar que ", archivo$url_vigente, " tenga la edici\u00f3n de ", nombre(archivo$edicion))
      } else {
        paste0(
          "El INEGI public\u00f3 la edici\u00f3n de ", nombre(hallada), " del DENUE en la direcci\u00f3n donde estaba la de ",
          nombre(archivo$edicion), " (", archivo$url_vigente, ")"
        )
      },
      ". La de ", nombre(archivo$edicion), " todav\u00eda no aparece en su direcci\u00f3n definitiva (", archivo$url,
      "). La funci\u00f3n no devuelve otra edici\u00f3n en su lugar: intenta m\u00e1s tarde o rep\u00f3rtalo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  if (conservar) {
    memoria_guardar(paste0("denue:", local), archivo$url_vigente)
  }
  resultado(zip, archivo$url_vigente)
}

# Dice si el INEGI ya tiene un zip en una direccion, sin descargarlo: pide su
# final, donde esta el indice. Cuando no lo tiene, el sitio responde con una
# pagina y, casi siempre, con el codigo 200. Si el servidor no acepta solicitudes
# parciales no se puede saber: se responde que si, y lo dira la descarga.
denue_publicado <- function(url) {
  respuesta <- tryCatch(
    inegi_ejecutar(zip_solicitud_parcial(inegi_url(url), paste0("-", zip_posicion(zip_tamano_cola())))),
    importinegi_sin_parcial = function(e) NULL
  )
  if (is.null(respuesta)) {
    return(TRUE)
  }
  # Los cuatro bytes con los que empieza el registro que cierra un zip
  final <- as.raw(c(0x50, 0x4b, 0x05, 0x06))
  cuerpo <- tryCatch(httr2::resp_body_raw(respuesta), error = function(e) raw())
  httr2::resp_status(respuesta) < 400 && length(grepRaw(final, cuerpo)) > 0
}

# Edicion que declaran los metadatos de un zip ("2026/11"), o NA si no se
# encuentra. Su titulo termina con el mes y el año ("... (DENUE) 11_2026") y
# tambien traen la fecha de modificacion ("Modified: 2026-11-25"). Si alguno de
# los dos es el de la edicion `esperada`, se devuelve esa: en ediciones
# anteriores, el titulo de algunos archivos es el de otra. Los metadatos solo se
# consultan en la edicion mas reciente.
denue_edicion_del_zip <- function(zip, esperada) {
  indice <- zip_indice_local(zip)
  entrada <- indice[grepl("(^|/)metadatos[^/]*[.]txt$", tolower(indice$nombre)), , drop = FALSE]
  if (nrow(entrada) == 0) {
    return(NA_character_)
  }
  archivo <- tempfile("importinegi_", fileext = ".txt")
  on.exit(unlink(archivo), add = TRUE)
  zip_local_entrada(zip, entrada[1, ], archivo)
  texto <- texto_de_bytes(readBin(archivo, what = "raw", n = file.size(archivo)))
  lineas <- strsplit(texto, "[\r\n]+")[[1]]
  buscar <- function(lineas, patron, forma) {
    sub(patron, forma, regmatches(lineas, regexpr(patron, lineas, perl = TRUE)), perl = TRUE)
  }
  ediciones <- c(
    buscar(lineas, "(?<![0-9])(0[1-9]|1[0-2])_(20[0-9]{2})(?![0-9])", "\\2/\\1"),
    buscar(grep("modified", lineas, ignore.case = TRUE, value = TRUE), "(20[0-9]{2})-(0[1-9]|1[0-2])-[0-9]{2}", "\\1/\\2")
  )
  if (esperada %in% ediciones) esperada else ediciones[1]
}

# Lectura de la tabla --------------------------------------------------------------------

# Descarga un CSV y lo lee: devuelve la tabla con los nombres del paquete, solo
# con lo que se pidio (`datos`), y su direccion (`url`).
denue_leer_tabla <- function(archivo, destino, claves, actividad) {
  descarga <- denue_descargar(archivo, destino)
  # Un archivo que no se pudo leer no se conserva: la siguiente llamada lo
  # descarga otra vez
  leido <- FALSE
  on.exit(if (!leido || !descarga$conservar) unlink(descarga$zip), add = TRUE)
  csv <- tempfile("importinegi_", fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  zip_local_entrada(descarga$zip, denue_ubicar_csv(descarga$zip), csv)
  denue_separar_encabezado(csv)
  datos <- texto_completar_signos(leer_csv(csv))
  names(datos) <- denue_renombrar(names(datos), archivo$edicion)
  datos <- denue_ordenar_columnas(datos)
  datos <- datos[denue_filas(datos, archivo$corte, claves, actividad), , drop = FALSE]
  leido <- TRUE
  list(datos = denue_limpiar(datos), url = descarga$url)
}

# Fila del indice de un zip con el CSV de los datos. Desde 2016, el zip trae
# tambien el diccionario, en CSV.
denue_ubicar_csv <- function(zip) {
  indice <- zip_indice_local(zip)
  nombres <- tolower(indice$nombre)
  tablas <- indice[grepl("[.]csv$", nombres) & !grepl("diccionario", nombres, fixed = TRUE), , drop = FALSE]
  if (nrow(tablas) == 0) {
    detener(
      "El archivo ", nombre_inegi(zip), " no tiene la estructura esperada: no contiene la tabla en CSV. Puedes ",
      "reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  tablas[which.max(tablas$tamano), , drop = FALSE]
}

# Separa el encabezado de un CSV de su primera fila. En cinco archivos por actividad
# de enero de 2016 les falta el salto de linea ("fecha_alta""1","TIENDA"...), y
# leer_csv() no daria error: tomaria los valores de esa fila como nombres de
# columna. El archivo, que debe ser una copia propia, solo cambia si hace falta.
denue_separar_encabezado <- function(archivo) {
  inicio <- readBin(archivo, what = "raw", n = 10000)
  linea <- inicio[seq_len(match(as.raw(0x0a), inicio, nomatch = length(inicio) + 1L) - 1L)]
  pegado <- grepRaw("[a-z_]\"\"[0-9]", linea, ignore.case = TRUE)
  if (length(pegado) == 0) {
    return(invisible(FALSE))
  }
  separado <- ruta_parcial(archivo)
  on.exit(unlink(separado), add = TRUE)
  origen <- file(archivo, open = "rb")
  salida <- file(separado, open = "wb")
  tryCatch({
    writeBin(c(readBin(origen, what = "raw", n = pegado + 1L), as.raw(0x0a)), salida)
    zip_copiar_bytes(origen, salida, file.size(archivo) - pegado - 1)
  }, finally = {
    close(origen)
    close(salida)
  })
  file.copy(separado, archivo, overwrite = TRUE)
  invisible(TRUE)
}

# Filas que se conservan. El corte por actividad trae todo el pais: se eligen las
# entidades. Los dos cortes se filtran por actividad: una clave incluye a todas
# las que empiezan con ella.
denue_filas <- function(datos, corte, claves, actividad) {
  filas <- rep(TRUE, nrow(datos))
  if (corte == "actividad" && !identical(claves, "00")) {
    filas <- rellenar_clave(denue_texto(datos$CVE_ENT), 2) %in% claves
  }
  if (!is.null(actividad)) {
    filas <- which(filas)
    codigos <- trimws(denue_texto(datos$CODIGO_ACT)[filas])
    pedidos <- lapply(actividad, function(clave) startsWith(codigos, clave))
    filas <- filas[which(Reduce(`|`, pedidos))]
    return(filas)
  }
  which(filas)
}

# Columnas -----------------------------------------------------------------------------

# Nombre vigente de cada titulo largo de los CSV de 2010 a 2015 (ya normalizado).
# En 2015, el INEGI publico unas entidades con el titulo largo y otras con el
# nombre corto, con las mismas columnas en el mismo orden: esa es la equivalencia
# oficial. Las que no existen desde 2015 llevan el nombre corto que tienen en los
# SHP de esos años (D_LLAVE, NIC, NOP, TELEFONO2, EXT_TEL1, EXT_TEL2, FAX,
# CORREOELE2, TIPO_UE, EST_PEROCU y ESTATUS). Decision del autor, 25-dic.
denue_titulos <- function() {
  c(
    "id" = "ID", "llave denue" = "D_LLAVE", "nic" = "NIC", "nop" = "NOP",
    "nombre de la unidad economica" = "NOM_ESTAB", "razon social" = "RAZ_SOCIAL",
    "codigo de la clase de actividad" = "CODIGO_ACT", "codigo de la clase de actividad scian" = "CODIGO_ACT",
    "nombre de la clase de actividad" = "NOMBRE_ACT", "nombre de clase de la actividad" = "NOMBRE_ACT",
    "nombre de clase dela actividad" = "NOMBRE_ACT",
    "personal ocupado estrato" = "PER_OCU", "descripcion estrato personal ocupado" = "PER_OCU",
    "descripcion de estrato de personal ocupado" = "PER_OCU",
    "tipo de vialidad" = "TIPO_VIAL", "nombre de la vialidad" = "NOM_VIAL",
    "calle avenida andador carretera manzana u otro" = "NOM_VIAL",
    "tipo entre vialidad 1" = "TIPO_V_E_1", "nombre entre vialidad 1" = "NOM_V_E_1",
    "tipo entre vialidad 2" = "TIPO_V_E_2", "nombre entre vialidad 2" = "NOM_V_E_2",
    "tipo vialidad posterior" = "TIPO_V_E_3", "nombre vialidad posterior" = "NOM_V_E_3",
    "tipo de entre vialidad 1" = "TIPO_V_E_1", "nombre de entre vialidad 1" = "NOM_V_E_1",
    "tipo de entre vialidad 2" = "TIPO_V_E_2", "nombre de entre vialidad 2" = "NOM_V_E_2",
    "tipo de entre vialidad 3" = "TIPO_V_E_3", "nombre de entre vialidad 3" = "NOM_V_E_3",
    "numero exterior o km" = "NUMERO_EXT", "numero exterior o kilometro" = "NUMERO_EXT",
    "letra exterior" = "LETRA_EXT", "edificio" = "EDIFICIO", "edificio piso o nivel" = "EDIFICIO",
    "edificio piso" = "EDIFICIO_E", "numero interior" = "NUMERO_INT", "numero o letra interior" = "NUMERO_INT",
    "letra interior" = "LETRA_INT", "tipo de asentamiento humano" = "TIPO_ASENT",
    "nombre de asentamiento humano" = "NOMB_ASENT", "tipo y nombre del asentamiento humano" = "NOMB_ASENT",
    "colonia fraccionamiento unidad habitacional o barrio" = "NOMB_ASENT",
    "tipo centro comercial" = "TIPOCENCOM",
    "corredor industrial centro comercial o mercado publico" = "NOM_CENCOM", "numero de local" = "NUM_LOCAL",
    "codigo postal" = "COD_POSTAL", "clave entidad" = "CVE_ENT", "clave entidad federativa" = "CVE_ENT",
    "entidad federativa" = "ENTIDAD", "clave municipio" = "CVE_MUN", "municipio" = "MUNICIPIO",
    "clave localidad" = "CVE_LOC", "localidad" = "LOCALIDAD", "area geoestadistica basica" = "AGEB",
    "manzana" = "MANZANA", "numero de telefono" = "TELEFONO", "numero de telefono 1" = "TELEFONO",
    "numero de telefono 2" = "TELEFONO2", "extension 1" = "EXT_TEL1", "extension 2" = "EXT_TEL2",
    "numero de fax" = "FAX", "correo electronico" = "CORREOELEC", "correo electronico 1" = "CORREOELEC",
    "correo electronico 2" = "CORREOELE2", "sitio en internet" = "WWW",
    "tipo de establecimiento" = "TIPOUNIECO", "tipo de unidad economica" = "TIPOUNIECO",
    "estatus de actualizacion" = "ESTATUS", "estatus de control de registros" = "ESTATUS",
    "fecha de incorporacion al denue" = "FECHA_ALTA", "latitud" = "LATITUD", "longitud" = "LONGITUD"
  )
}

# Nombre vigente de los campos de los SHP de 2010 a 2013. Los demas campos de esos
# años ya se llaman como hoy, o no existen hoy.
denue_campos <- function() {
  c(
    NOM_PROPIE = "RAZ_SOCIAL", CLASE_ACT = "CODIGO_ACT", DESC_ACT = "NOMBRE_ACT", PERS_OCUP = "PER_OCU",
    DES_PEROCU = "PER_OCU", TIPO_CALLE = "TIPO_VIAL", CALLE = "NOM_VIAL", TIPO_VIAL1 = "TIPO_V_E_1",
    CALLE_1 = "NOM_V_E_1", TIPO_VIAL2 = "TIPO_V_E_2", CALLE_2 = "NOM_V_E_2", TIPO_VIAL3 = "TIPO_V_E_3",
    CALLE_3 = "NOM_V_E_3", COLONIA = "NOMB_ASENT", CENTRO_COM = "NOM_CENCOM", CVE_EDO = "CVE_ENT",
    TELEFONO1 = "TELEFONO", CORREOEL_1 = "CORREOELE2", TIPO_ESTAB = "TIPOUNIECO", ALTA = "FECHA_ALTA"
  )
}

# Nombres de las columnas de un archivo, iguales en todas las ediciones y en los
# dos formatos. Desde 2016 son los del INEGI, en mayusculas.
denue_renombrar <- function(nombres, edicion) {
  titulos <- denue_titulos()
  limpios <- normalizar_texto(nombres)
  nuevos <- unname(titulos[limpios])
  nuevos[is.na(nuevos)] <- toupper(trimws(nombres[is.na(nuevos)]))
  if (as.integer(substr(edicion, 1, 4)) > 2013L) {
    return(nuevos)
  }

  campos <- denue_campos()
  cortos <- nuevos %in% names(campos)
  nuevos[cortos] <- unname(campos[nuevos[cortos]])
  # En 2012 y 2013 hay dos columnas del estrato de personal: la clave y la
  # descripcion, que es lo que hoy trae PER_OCU. En 2012, dos del tipo: el del
  # establecimiento, que es TIPOUNIECO, y el de la unidad economica
  if (sum(nuevos == "PER_OCU") > 1) {
    nuevos[limpios == "personal ocupado estrato"] <- "EST_PEROCU"
  }
  if (sum(nuevos == "TIPOUNIECO") > 1) {
    nuevos[limpios == "tipo de unidad economica"] <- "TIPO_UE"
  }
  # En 2012, los CSV de 30 entidades tienen dos titulos cambiados: la columna
  # "Extension 1" trae el segundo telefono y "Numero de telefono 2", la extension.
  # Se reconocen por su orden: los de Guerrero y Jalisco, que estan bien, traen
  # primero los dos telefonos
  extension <- match("extension 1", limpios)
  if (!is.na(extension) && identical(limpios[extension + 1], "numero de telefono 2")) {
    nuevos[extension + 0:1] <- c("TELEFONO2", "EXT_TEL1")
  }
  nuevos
}

# Deja la latitud antes que la longitud, como en las demas ediciones. En 2012, los CSV
# de Guerrero y Jalisco traen primero el titulo de la longitud. En el de Jalisco,
# ademas, los dos titulos estan cambiados: se reconoce porque en Mexico toda longitud
# es negativa.
denue_ordenar_columnas <- function(datos) {
  latitud <- match("LATITUD", names(datos))
  longitud <- match("LONGITUD", names(datos))
  if (is.na(latitud) || is.na(longitud)) {
    return(datos)
  }
  if (isTRUE(mean(suppressWarnings(as.numeric(datos[[latitud]])) < 0, na.rm = TRUE) > 0.5)) {
    names(datos)[c(latitud, longitud)] <- c("LONGITUD", "LATITUD")
    return(denue_ordenar_columnas(datos))
  }
  if (latitud < longitud) {
    return(datos)
  }
  orden <- seq_along(datos)
  orden[c(longitud, latitud)] <- c(latitud, longitud)
  datos[orden]
}

# Estratos de personal ocupado, como los escribe el INEGI desde 2015.
denue_estratos <- function() {
  c(
    "0 a 5 personas", "6 a 10 personas", "11 a 30 personas", "31 a 50 personas", "51 a 100 personas",
    "101 a 250 personas", "251 y m\u00e1s personas"
  )
}

# Ancho de las claves geograficas.
denue_anchos <- function() {
  c(CVE_ENT = 2, CVE_MUN = 3, CVE_LOC = 4, AGEB = 4, CVE_AGEB = 4, MANZANA = 3, CVE_MZA = 3)
}

# Una columna como texto. Los numeros enteros se escriben completos:
# as.character() daria "1e+05" para 100000.
denue_texto <- function(valores) {
  if (is.character(valores)) {
    return(valores)
  }
  if (!is.numeric(valores)) {
    return(as.character(valores))
  }
  texto <- rep(NA_character_, length(valores))
  presentes <- !is.na(valores)
  texto[presentes] <- format(valores[presentes], scientific = FALSE, trim = TRUE, digits = 15)
  texto
}

# Deja igual el contenido de las columnas en todas las ediciones y en los dos
# formatos. Recibe el texto como lo dejan los lectores (texto_ordenar()):
#
#   - ID, D_LLAVE, LATITUD y LONGITUD son numeros, como en los SHP, y tambien OID,
#     que solo esta en algunos de ellos; lo demas, texto (regla C-3).
#   - Las marcas de "no aplica" son NA (regla F-3). "NINGUNO" y "SN" (sin numero)
#     se conservan.
#   - Las claves llevan sus ceros a la izquierda. En 23 archivos, que parecen haber
#     pasado por una hoja de calculo, se perdieron. En el codigo postal solo se
#     repone el de la Ciudad de Mexico: es la unica entidad cuyos codigos empiezan
#     con cero, y en las demas uno de cuatro cifras es otra cosa ("9999").
#   - Los estratos de personal de los SHP de 2015, cortados a 15 bytes, se
#     completan: solo hay siete.
denue_limpiar <- function(datos) {
  numeros <- intersect(c("ID", "D_LLAVE", "OID", "LATITUD", "LONGITUD"), names(datos))
  for (columna in names(datos)) {
    datos[[columna]] <- if (columna %in% numeros) {
      denue_numero(datos[[columna]], columna)
    } else {
      denue_texto(datos[[columna]])
    }
  }
  datos <- nulos_a_na(datos, usyv_marcas())
  anchos <- denue_anchos()
  for (columna in intersect(names(anchos), names(datos))) {
    datos[[columna]] <- rellenar_clave(datos[[columna]], anchos[[columna]])
  }
  if ("COD_POSTAL" %in% names(datos)) {
    # En 2010 no hay claves, solo el nombre de la entidad
    capital <- (datos[["CVE_ENT"]] %||% datos[["ENTIDAD"]]) %in% c("09", "DISTRITO FEDERAL")
    cortos <- which(capital & grepl("^[0-9]{4}$", datos$COD_POSTAL) & datos$COD_POSTAL != "9999")
    datos$COD_POSTAL[cortos] <- paste0("0", datos$COD_POSTAL[cortos])
  }
  if ("PER_OCU" %in% names(datos)) {
    distintos <- unique(datos$PER_OCU)
    datos$PER_OCU <- denue_completar_estrato(distintos)[match(datos$PER_OCU, distintos)]
  }
  rownames(datos) <- NULL
  datos
}

# Convierte una columna a numero. ID es un entero.
denue_numero <- function(valores, columna) {
  numeros <- suppressWarnings(as.numeric(valores))
  if (is.character(valores)) {
    ilegibles <- is.na(numeros) & !is.na(valores) & !toupper(valores) %in% usyv_marcas()
    if (any(ilegibles)) {
      warning(
        "La columna `", columna, "` tiene ", sum(ilegibles), if (sum(ilegibles) == 1) " valor que no es un n\u00famero" else
          " valores que no son n\u00fameros", " (por ejemplo, ", comillas(valores[ilegibles][1]), "): se devuelve",
        if (sum(ilegibles) > 1) "n", " como NA.",
        call. = FALSE
      )
    }
  }
  enteros <- columna == "ID" && all(is.na(numeros) | (numeros == trunc(numeros) & abs(numeros) <= .Machine$integer.max))
  if (enteros) as.integer(numeros) else numeros
}

# Completa un estrato cortado a 15 bytes: en UTF-8, 14 letras si lleva un acento
# ("251 y mas pers").
denue_completar_estrato <- function(valores) {
  estratos <- denue_estratos()
  a_quince <- nchar(valores, "bytes") == 15 | nchar(valores, "chars") == 15
  cortados <- which(a_quince & !valores %in% estratos)
  for (i in cortados) {
    completo <- estratos[startsWith(estratos, valores[i])]
    if (length(completo) == 1) {
      valores[i] <- completo
    }
  }
  valores
}

# Une las tablas de varios archivos, columna por columna: cada una se suelta de
# sus tablas al unirla, para no tener dos copias completas en la memoria. Para que
# eso sirva, nadie mas debe conservar las tablas: `tablas` puede ser una funcion que
# las entrega y las olvida. Las columnas que faltan en un archivo se llenan con NA.
# Pasa con Zacatecas en 2011, que ya se aviso (denue_avisar()), y con OID, un
# consecutivo que en noviembre de 2019 solo traen siete SHP. En cualquier otro caso,
# una advertencia.
#
# En la edicion de noviembre de 2026 (6.15 millones de establecimientos), la tabla ocupa
# 3 GB y la capa, 5.5 (medido el 27 de diciembre de 2026, en GitHub). Al leerlas, R llega
# a 7.5 y a 9.1 GB (medido ese dia con archivos inventados del mismo tamaño).
denue_unir <- function(tablas, esperado = FALSE) {
  if (is.function(tablas)) {
    tablas <- tablas()
  }
  if (length(tablas) == 1) {
    return(tablas[[1]])
  }
  filas <- vapply(tablas, nrow, integer(1))
  columnas <- unique(unlist(lapply(tablas, names)))
  iguales <- vapply(tablas, function(tabla) length(setdiff(columnas, c(names(tabla), "OID"))) == 0, logical(1))
  if (!esperado && !all(iguales)) {
    warning(
      "Los archivos no tienen las mismas columnas; las que faltan en alguno se llenaron con NA.",
      call. = FALSE
    )
  }
  unida <- vector("list", length(columnas))
  names(unida) <- columnas
  for (columna in columnas) {
    unida[[columna]] <- unlist(
      lapply(seq_along(tablas), function(i) tablas[[i]][[columna]] %||% rep(NA, filas[i])),
      use.names = FALSE
    )
    for (i in seq_along(tablas)) {
      tablas[[i]][[columna]] <- NULL
    }
  }
  attr(unida, "row.names") <- .set_row_names(sum(filas))
  class(unida) <- "data.frame"
  unida
}

# Flujo de las dos funciones ---------------------------------------------------------------

# `formato` es "csv" en denue_tablas() y "shp" en denue_mapas().
denue_obtener <- function(year, mes, estado, actividad, scian, formato) {
  funcion <- if (formato == "csv") "denue_tablas" else "denue_mapas"
  archivos <- denue_archivos()
  catalogo <- denue_catalogo(archivos, funcion)
  if (nrow(catalogo) == 0) {
    detener("El registro de bases de datos no tiene las ediciones del DENUE.")
  }
  sectores <- denue_sectores(archivos)
  year <- denue_validar_year(year, catalogo, funcion)
  mes <- denue_validar_mes(mes, year, catalogo, sectores, funcion)
  claves <- denue_claves(estado, sectores)
  actividad <- denue_validar_actividad(actividad, catalogo, sectores)
  scian <- denue_validar_scian(scian, catalogo, sectores)
  edicion <- denue_elegir_edicion(year, mes, scian, catalogo)
  candidatos <- denue_candidatos(archivos, edicion$clave, formato)
  seleccion <- denue_elegir_archivos(candidatos, claves, actividad, edicion)
  if (formato == "shp") {
    requiere_paquete("sf")
  }
  denue_avisar(seleccion, candidatos, claves, actividad, edicion, sin_estado = is.null(estado))

  leer <- if (formato == "csv") {
    denue_leer_tabla
  } else {
    tablas <- denue_candidatos(archivos, edicion$clave, "csv")
    function(archivo, destino, claves, actividad) denue_leer_capa(archivo, destino, claves, actividad, tablas)
  }
  partes <- denue_leer_archivos(seleccion, claves, actividad, leer)
  fuentes <- vapply(partes, function(parte) parte$url, character(1))
  geometrias <- lapply(partes, function(parte) parte$geometria)
  entregar <- function() {
    tablas <- lapply(partes, function(parte) parte$datos)
    partes <<- NULL
    tablas
  }
  resultado <- denue_unir(entregar, esperado = edicion$clave == "2011")
  denue_avisar_vacias(resultado, claves, actividad, edicion)
  if (formato == "shp") {
    resultado <- denue_armar_capa(resultado, geometrias)
    coordenadas <- crs_mensaje(resultado)
    if (!is.null(coordenadas)) {
      message(coordenadas)
    }
  }
  attr(resultado, "fuente") <- fuentes
  resultado
}

# Descarga y lee los archivos de la seleccion, uno por uno. Si son varios y uno
# falla, los que ya se descargaron se conservan en la carpeta temporal de la
# sesion, para que al repetir la llamada solo se descarguen los que faltan (D-5);
# si todos se leen bien, se borran.
denue_leer_archivos <- function(seleccion, claves, actividad, leer) {
  temporal <- nrow(seleccion) > 1 && !inegi_cache()
  destinos <- if (temporal) ruta_reintento(seleccion$url)
  partes <- vector("list", nrow(seleccion))
  for (i in seq_along(partes)) {
    partes[[i]] <- tryCatch(
      leer(seleccion[i, ], destinos[i], claves, actividad),
      error = function(e) {
        guardados <- if (temporal) sum(file.exists(destinos)) else 0L
        if (guardados == 0) {
          stop(e)
        }
        detener(conditionMessage(e), " ", aviso_reintento(guardados))
      }
    )
  }
  if (temporal) {
    unlink(destinos)
  }
  partes
}

# Dice que claves de actividad no tiene ningun establecimiento, y el clasificador
# de la edicion: es la causa mas probable de una tabla vacia.
denue_avisar_vacias <- function(datos, claves, actividad, edicion) {
  con_datos <- vapply(actividad %||% character(), function(clave) any(startsWith(datos$CODIGO_ACT, clave), na.rm = TRUE), NA)
  vacias <- actividad[!con_datos]
  if (length(vacias) == 0) {
    return(invisible(NULL))
  }
  message(
    "Ning\u00fan establecimiento", if (!identical(claves, "00")) paste(" de", denue_nombres_estado(claves)), " tiene ",
    if (length(vacias) == 1) "la actividad " else "las actividades ", etoe_lista(vacias), ". La edici\u00f3n de ",
    denue_nombre(edicion), " usa el SCIAN ", edicion$scian, "."
  )
}
