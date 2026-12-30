# Motor de las encuestas que el INEGI publica en un zip nacional por edicion ----
#
# Lo usan enadid(), enasem(), endutih(), enif() y enut(). Que ediciones, bases y tablas hay, y
# en que archivos vienen, lo dice el registro (reglas D-1 y D-11), en dos tablas por
# proyecto que tienen las mismas columnas (enadid_bases y enadid_tablas, enut_bases y
# enut_tablas, y las demas) y se editan en data-raw:
#
#   *_bases       Una fila por edicion y base.
#     titulo      Descripcion de la base en bases_importinegi().
#     archivo     Expresion regular que reconoce, por su nombre, el zip de la
#                 edicion en que viene la base: el INEGI puede publicar otros zip
#                 en la misma pagina.
#     formato     "dbf" o "csv": el de los archivos de datos.
#   *_tablas      Una fila por tabla de cada base, en el orden en que se devuelven.
#     archivos    Archivos de la tabla, sin la extension y separados con
#                 espacios. Si son varios, se unen (ver encuesta_unir()).
#     lugar       Zip interno o carpeta donde estan. Vacio, donde sea.
#     llave       Columnas que identifican cada fila, separadas con espacios. En tres
#                 tablas de la ENADID, donde ninguna lo hace, las de su hogar.
#     entidad     De donde sale la entidad federativa de cada fila: la columna
#                 que empieza con su clave, en mayusculas, o la tabla de la misma
#                 edicion que la tiene, en minusculas (la de las viviendas).
#                 Vacia si el INEGI no la publica (regla E-7).
#
# Los nombres de los archivos mezclan mayusculas y minusculas: en las tablas van
# en minusculas y asi se comparan.

# Tablas de cada edicion y base que lee esta version o, con `edicion` (una fila de
# encuesta_ediciones()), solo las suyas. La entidad que el INEGI no publica es NA.
encuesta_tablas <- function(proyecto, edicion = NULL) {
  tablas <- registro_tabla(paste0(proyecto, "_tablas"))
  tablas$entidad[tablas$entidad == ""] <- NA_character_
  tablas <- tablas[registro_se_lee(proyecto, tablas$year, tablas$base), , drop = FALSE]
  if (!is.null(edicion)) {
    tablas <- tablas[tablas$year == edicion$year & tablas$base == edicion$base, , drop = FALSE]
  }
  rownames(tablas) <- NULL
  tablas
}

# Partes de un texto de encuesta_tablas() separadas con espacios.
encuesta_partes <- function(texto) {
  strsplit(texto, " ", fixed = TRUE)[[1]]
}

# Bases que se pueden descargar, una fila por edicion y base, con la direccion y
# el tamano del zip en que viene cada una y la direccion del descriptor de
# archivos de la edicion. Solo incluye las que tienen sus tablas y su zip en el
# registro. El titulo del descriptor empieza igual en todas ("Descriptor de
# archivos (FD)"), aunque en la ENDUTIH de 2025 viene mal escrito. Si la pagina tiene
# los archivos de otro producto, los titulos llevan antes su apartado ("ENADID
# 2018|Base de datos"): el descriptor es el del mismo apartado que el zip.
encuesta_ediciones <- function(proyecto) {
  bases <- registro_tabla(paste0(proyecto, "_bases"))
  tablas <- encuesta_tablas(proyecto)
  bases <- bases[paste(bases$year, bases$base) %in% paste(tablas$year, tablas$base), , drop = FALSE]
  registro <- registro_inegi()
  registro <- registro[registro$proyecto == proyecto, , drop = FALSE]
  direccion <- registro_url(registro)
  posicion <- vapply(seq_len(nrow(bases)), function(i) {
    propios <- which(registro$edicion == bases$year[i] & grepl(bases$archivo[i], tolower(basename(direccion))))
    if (length(propios) == 1) propios else NA_integer_
  }, integer(1))
  apartado <- ifelse(grepl("|", registro$titulo, fixed = TRUE), sub("[|][^|]*$", "", registro$titulo), "")
  es_descriptor <- startsWith(normalizar_texto(sub("^.*[|]", "", registro$titulo)), "descriptor")
  descriptores <- direccion[es_descriptor]
  donde <- paste(registro$edicion, apartado)
  ediciones <- data.frame(
    bases[c("year", "base", "titulo", "formato")],
    url = direccion[posicion],
    tamano = registro$tamano[posicion],
    bytes = registro$bytes[posicion],
    descriptor = descriptores[match(donde[posicion], donde[es_descriptor])],
    stringsAsFactors = FALSE
  )
  ediciones <- ediciones[!is.na(posicion), , drop = FALSE]
  rownames(ediciones) <- NULL
  ediciones
}

# Filas del proyecto en bases_importinegi(): una por edicion y base. `tamano_mb` es
# el del zip de la edicion, que puede traer varias bases.
encuesta_bases <- function(proyecto) {
  ediciones <- encuesta_ediciones(proyecto)
  tablas <- encuesta_tablas(proyecto)
  data.frame(
    proyecto = rep(proyecto, nrow(ediciones)),
    year = ediciones$year,
    modulo = rep(NA_character_, nrow(ediciones)),
    base = ediciones$base,
    descripcion = ediciones$titulo,
    tablas = vapply(seq_len(nrow(ediciones)), function(i) {
      paste(tablas$tabla[tablas$year == ediciones$year[i] & tablas$base == ediciones$base[i]], collapse = ", ")
    }, character(1)),
    cobertura = rep("nacional", nrow(ediciones)),
    formato = ediciones$formato,
    tamano_mb = round(round(ediciones$bytes) / 1024^2, 1),
    stringsAsFactors = FALSE
  )
}

# Validacion de los argumentos -------------------------------------------------

# Los nombres se comparan sin mayusculas, acentos, espacios ni guiones: "VAR
# CREA" y "var_crea" son la misma tabla.
encuesta_compacto <- function(texto) {
  gsub(" ", "", normalizar_texto(texto), fixed = TRUE)
}

# Tabla del paquete que nombra un texto, o NULL si no nombra ninguna. Reconoce
# el nombre del paquete ("sdem") y el del archivo del INEGI ("TSDEM";
# "tic_2020_usuarios2" o solo "usuarios2"; "stsdem_e2" o, como lo llama el descriptor
# de la ENIF de 2012, "tsdem"). Las funciones solo aceptan el primero (regla I-6): el
# segundo sirve para que los errores digan como se llama la tabla en el paquete. Con
# `year`, solo los de esa edicion.
encuesta_es_tabla <- function(texto, proyecto, year = NULL) {
  if (!is.character(texto) || length(texto) != 1 || is.na(texto)) {
    return(NULL)
  }
  tablas <- encuesta_tablas(proyecto)
  if (!is.null(year)) {
    tablas <- tablas[tablas$year == year, , drop = FALSE]
  }
  archivos <- lapply(tablas$archivos, encuesta_partes)
  sin_prefijo <- lapply(archivos, function(nombres) {
    sub("^s(t.+)_e2$", "\\1", sub("^(tic_[0-9]{4}|tr_[a-z]+|tr_enasem[0-9]{2})_", "", nombres))
  })
  nombres <- c(tablas$tabla, unlist(archivos), unlist(sin_prefijo))
  posicion <- match(encuesta_compacto(texto), encuesta_compacto(nombres))
  if (is.na(posicion)) NULL else c(tablas$tabla, rep(rep(tablas$tabla, lengths(archivos)), 2))[posicion]
}

# Tablas pedidas, con su nombre del paquete. Sin `tabla`, todas las de la edicion.
# `pista` recibe lo que se escribio, la tabla que nombra y la edicion, y devuelve una frase
# que se agrega al error, o NULL. `tema` es de que trata la tabla que la funcion une (ver
# encuesta_avisar_union()).
encuesta_validar_tabla <- function(tabla, proyecto, year, pista = function(escrita, tabla, year) NULL, tema = NULL) {
  tablas <- encuesta_tablas(proyecto)
  de_la_edicion <- tablas[tablas$year == year, , drop = FALSE]
  propias <- de_la_edicion$tabla
  if (is.null(tabla)) {
    return(propias)
  }
  disponibles <- paste0(" Tablas de ", proyecto, "(", year, "): ", enumerar(propias), ".")
  if (!is.character(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    detener("`tabla` debe ser el nombre de una o varias tablas.", disponibles)
  }
  nombres <- unique(tablas$tabla)
  pedidas <- nombres[match(encuesta_compacto(tabla), encuesta_compacto(nombres))]
  ajenas <- which(!pedidas %in% propias)
  if (length(ajenas) > 0) {
    detalle <- vapply(ajenas, function(i) {
      escrita <- paste0("`tabla = ", comillas(tabla[i]), "`")
      # El nombre que el INEGI da a un archivo, en cualquier edicion
      nombre <- encuesta_es_tabla(tabla[i], proyecto)
      if (is.null(nombre)) {
        return(paste0(escrita, " no es una tabla de la ", toupper(proyecto), "."))
      }
      if (!nombre %in% propias) {
        years <- unique(tablas$year[tablas$tabla == nombre])
        return(paste0(
          "La tabla ", comillas(nombre), " no existe en la edici\u00f3n ", year, ": existe en ", enumerar_y(years), ".",
          pista(tabla[i], nombre, year)
        ))
      }
      partes <- encuesta_partes(de_la_edicion$archivos[propias == nombre])
      if (length(partes) > 1) {
        paste0(
          escrita, " no se pide aparte: el INEGI publica la tabla de ", tema %||% nombre, " en ", enumerar_y(partes),
          ", y ", proyecto, "() los une. Usa `tabla = ", comillas(nombre), "`.", pista(tabla[i], nombre, year)
        )
      } else if (is.null(encuesta_es_tabla(tabla[i], proyecto, year))) {
        paste0(escrita, " no es una tabla de la ", toupper(proyecto), ".")
      } else {
        paste0(
          escrita, " es el nombre que el INEGI da al archivo de esa tabla. En el paquete, esa tabla se llama ",
          comillas(nombre), "."
        )
      }
    }, character(1))
    detener(paste(unique(detalle), collapse = " "), disponibles)
  }
  unique(pedidas)
}

# Claves de las entidades de `estado`, o NULL si es todo el pais. Si el valor es
# una tabla, el error lo dice (regla A-10).
encuesta_entidades <- function(estado, proyecto) {
  tryCatch(gobierno_entidades(estado), error = function(e) {
    for (valor in as.list(estado)) {
      tabla <- encuesta_es_tabla(valor, proyecto)
      if (!is.null(tabla)) {
        detener(
          "`estado = ", comillas(valor), "` no es una entidad. ", comillas(tabla), " es una tabla: ",
          "escr\u00edbela con `tabla = ", comillas(tabla), "`."
        )
      }
    }
    stop(e)
  })
}

# Entidades que se conservan del archivo nacional de una edicion, con el aviso de
# que se eligen ahi (regla X-2). NULL es todo el pais: porque no se pidio ninguna
# o porque el INEGI no publica la entidad, y entonces tambien se avisa (regla
# E-7). `que` es la encuesta o su base, con el articulo ("la ENDUTIH").
encuesta_elegir_entidades <- function(entidades, proyecto, edicion, que) {
  if (is.null(entidades)) {
    return(NULL)
  }
  if (anyNA(encuesta_tablas(proyecto, edicion)$entidad)) {
    message(
      "El INEGI no publica la entidad federativa en ", que, " de ", edicion$year,
      ": se devuelve completa, con todo el pa\u00eds. `estado` no puede elegir sus filas."
    )
    return(NULL)
  }
  avisar_archivo_nacional(paste("la", toupper(proyecto), "de", edicion$year), entidades, edicion$tamano)
  entidades
}

# Contenido del zip ------------------------------------------------------------

# Nombre con que el zip guarda uno de sus archivos, que se busca en minusculas.
# Con `carpeta`, solo en la carpeta de ese nombre.
encuesta_buscar <- function(zip, archivo, carpeta = "") {
  contenido <- encuesta_contenido(zip, carpeta)
  hallado <- contenido$original[basename(contenido$ruta) == archivo]
  if (length(hallado) != 1) {
    detener(
      "El archivo ", nombre_inegi(zip), " no contiene ", comillas(archivo),
      if (nzchar(carpeta)) paste0(" en la carpeta ", comillas(carpeta)), ". Contiene: ",
      if (nrow(contenido) > 0) enumerar(basename(contenido$original), maximo = 15) else "nada",
      ". Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  hallado
}

# Archivos de un zip, o de una de sus carpetas: el nombre con que los guarda y su
# ruta en minusculas.
encuesta_contenido <- function(zip, carpeta = "") {
  lista <- tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL)
  if (is.null(lista) || nrow(lista) == 0) {
    detener("No se pudo leer el contenido de ", nombre_inegi(zip), ".")
  }
  ruta <- tolower(gobierno_ruta(lista$Name))
  propio <- !endsWith(ruta, "/") & (!nzchar(carpeta) | basename(dirname(ruta)) == carpeta)
  data.frame(original = lista$Name[propio], ruta = ruta[propio], stringsAsFactors = FALSE)
}

# Nota del INEGI que acompana a los archivos de una base, o NULL si no hay.
# `fila` es una tabla de esa base, con la columna `zip`.
encuesta_nota <- function(fila) {
  contenido <- encuesta_contenido(fila$zip, if (endsWith(fila$lugar, ".zip")) "" else fila$lugar)
  enoe_nota(fila$zip, contenido$original[endsWith(contenido$ruta, ".txt")])
}

# Lectura de las tablas --------------------------------------------------------

# Lee un archivo del zip; solo descomprime ese archivo.
encuesta_leer_archivo <- function(zip, ruta) {
  carpeta <- inegi_descomprimir(zip, anidados = FALSE, archivos = ruta)
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  datos <- leer_tabla(buscar_archivos(carpeta)[1])
  names(datos) <- toupper(names(datos))
  # Lo agrega foreign::read.dbf() y se pierde al elegir filas: se quita para que
  # las tablas tengan la misma forma con y sin `estado`
  attr(datos, "data_types") <- NULL
  datos
}

# Convierte en numero los factores de expansion que el archivo guarda como texto.
encuesta_factores <- function(datos, factores) {
  for (factor in intersect(factores, names(datos))) {
    datos[factor] <- convertir_numericas(datos[factor], ceros = TRUE)
  }
  datos
}

# Une los archivos en que el INEGI divide una tabla: el modulo de la ENUT de 2009
# y 2014, los usuarios de la ENDUTIH desde 2020, las mujeres de la ENADID, la persona
# elegida de la ENIF hasta 2018 y las personas fallecidas de la ENASEM hasta 2021 (regla
# R-6). Tienen las mismas personas, pero
# pueden venir en distinto orden: se unen por la llave. Las columnas que se repiten (la
# llave, las geograficas, las del diseno muestral y el factor) tienen los mismos valores
# en todos y quedan una sola vez.
encuesta_unir <- function(partes, llave, tabla, proyecto) {
  # Un numero puede ser entero en un archivo y decimal en otro: importa su valor
  mismos <- function(a, b) identical(a, b) || (is.numeric(a) && is.numeric(b) && identical(as.numeric(a), as.numeric(b)))
  unida <- partes[[1]]
  personas <- enoe_clave(unida, encuesta_exigir(unida, llave, proyecto))
  for (parte in partes[-1]) {
    fila <- match(personas, enoe_clave(parte, encuesta_exigir(parte, llave, proyecto)))
    if (length(personas) != nrow(parte) || anyNA(fila) || anyDuplicated(fila) > 0) {
      detener(
        "Los archivos en que el INEGI divide la tabla ", comillas(tabla), " no tienen las mismas personas, as\u00ed que ",
        "no se pueden unir. Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
      )
    }
    repetidas <- intersect(names(unida), names(parte))
    iguales <- vapply(repetidas, function(columna) mismos(unida[[columna]], parte[[columna]][fila]), logical(1))
    if (!all(iguales)) {
      warning(
        "Tabla ", comillas(tabla), ": los valores de ", enumerar(repetidas[!iguales]), " no son los mismos en todos ",
        "los archivos en que el INEGI la divide. Se conservan los del primero.",
        call. = FALSE
      )
    }
    nuevas <- setdiff(names(parte), names(unida))
    unida[nuevas] <- lapply(parte[nuevas], function(valores) valores[fila])
  }
  unida
}

# Devuelve `columnas` despues de comprobar que la tabla las tiene.
encuesta_exigir <- function(datos, columnas, proyecto) {
  faltan <- setdiff(columnas, names(datos))
  if (length(faltan) > 0) {
    detener(
      "Una tabla de la ", toupper(proyecto), " no tiene ", if (length(faltan) == 1) "la columna " else "las columnas ",
      enumerar(faltan), ", que hacen falta para elegir o unir sus filas. Columnas: ",
      enumerar(names(datos), maximo = 12), ". Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  columnas
}

# Conserva las filas de las entidades pedidas (claves de dos digitos). `origen`
# es la columna `entidad` de encuesta_tablas(). Donde es una tabla, las filas
# toman la entidad que tiene ahi su vivienda: `viviendas` es una lista con esa
# tabla (`datos`), su llave y la columna de su entidad.
encuesta_filtrar <- function(datos, entidades, origen, proyecto, viviendas = NULL) {
  if (encuesta_de_otra(origen)) {
    llave <- encuesta_exigir(datos, viviendas$llave, proyecto)
    encuesta_exigir(viviendas$datos, c(llave, viviendas$entidad), proyecto)
    fila <- match(enoe_clave(datos, llave), enoe_clave(viviendas$datos, llave))
    clave <- viviendas$datos[[viviendas$entidad]][fila]
  } else {
    clave <- datos[[encuesta_exigir(datos, origen, proyecto)]]
  }
  datos <- datos[substr(clave, 1, 2) %in% entidades, , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

# TRUE si la entidad de una tabla sale de otra: las tablas se escriben en
# minusculas y las columnas, en mayusculas.
encuesta_de_otra <- function(origen) {
  !is.na(origen) & origen == tolower(origen)
}

# Avisa que la funcion unio los archivos en que el INEGI divide una tabla (`fila`,
# de encuesta_tablas()). Siempre se dice cuando una tabla no va en su forma original
# (regla A-11, decision del autor, 26-dic-2026). `tema` es de que trata la tabla, si
# su nombre no lo dice ("uso del tiempo"), y `unidad`, lo que es cada fila.
encuesta_avisar_union <- function(proyecto, year, fila, tema = NULL, unidad = "persona") {
  archivos <- encuesta_partes(fila$archivos)
  cuantos <- if (length(archivos) <= 4) c("dos", "tres", "cuatro")[length(archivos) - 1] else length(archivos)
  message(
    "El INEGI publica la tabla de ", tema %||% fila$tabla, " de la ", toupper(proyecto), " de ", year, " en ", cuantos,
    " archivos: ", enumerar_y(archivos), ". ", proyecto, "() los une en una sola tabla, ", comillas(fila$tabla),
    ", con una fila por ", unidad, "."
  )
}

# Descarga el zip de una edicion (una fila de encuesta_ediciones()), lee las
# tablas pedidas y arma el resultado. `ajustar` es lo que cada encuesta hace a una
# tabla ya leida, y `tema` y `unidad`, los de la tabla que se une (ver
# encuesta_avisar_union()).
encuesta_leer <- function(proyecto, edicion, pedidas, entidades, ajustar = identity, tema = NULL, unidad = "persona") {
  tablas <- encuesta_tablas(proyecto, edicion)
  zip <- inegi_descargar(edicion$url, tamano = edicion$tamano)
  if (!isTRUE(getOption("importinegi.cache", FALSE))) {
    on.exit(unlink(zip), add = TRUE)
  }

  # Si la entidad de una tabla sale de otra, esa se lee aunque no se haya pedido
  origen <- tablas$entidad[tablas$tabla %in% pedidas]
  otra <- if (is.null(entidades)) character() else unique(origen[encuesta_de_otra(origen)])
  plan <- tablas[tablas$tabla %in% c(pedidas, otra), , drop = FALSE]
  plan$zip <- zip
  internos <- unique(plan$lugar[endsWith(plan$lugar, ".zip")])
  if (length(internos) > 0) {
    rutas <- vapply(internos, function(interno) encuesta_buscar(zip, interno), character(1), USE.NAMES = FALSE)
    carpeta <- inegi_descomprimir(zip, anidados = FALSE, archivos = rutas)
    on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
    extraidos <- buscar_archivos(carpeta)
    plan$zip <- extraidos[match(plan$lugar, tolower(basename(extraidos)))]
  }

  nota <- encuesta_nota(plan[1, , drop = FALSE])
  if (!is.null(nota)) {
    message("Nota del INEGI sobre los archivos de la ", toupper(proyecto), " de ", edicion$year, ":\n", nota)
  }

  leer <- function(fila) {
    carpeta <- if (endsWith(fila$lugar, ".zip")) "" else fila$lugar
    partes <- lapply(paste0(encuesta_partes(fila$archivos), ".", edicion$formato), function(archivo) {
      encuesta_leer_archivo(fila$zip, encuesta_buscar(fila$zip, archivo, carpeta))
    })
    if (length(partes) == 1) {
      return(ajustar(partes[[1]]))
    }
    unida <- encuesta_unir(partes, encuesta_partes(fila$llave), fila$tabla, proyecto)
    encuesta_avisar_union(proyecto, edicion$year, fila, tema, unidad)
    ajustar(unida)
  }
  con_atributos <- function(resultado, llave) {
    attr(resultado, "fuente") <- edicion$url
    attr(resultado, "descriptor") <- edicion$descriptor
    attr(resultado, "llave") <- llave
    resultado
  }
  viviendas <- if (length(otra) > 0) {
    fila <- plan[plan$tabla == otra, , drop = FALSE]
    list(datos = leer(fila), llave = encuesta_partes(fila$llave), entidad = fila$entidad)
  }
  leidas <- lapply(stats::setNames(pedidas, pedidas), function(nombre) {
    fila <- plan[plan$tabla == nombre, , drop = FALSE]
    datos <- if (nombre %in% otra) viviendas$datos else leer(fila)
    if (!is.null(entidades)) {
      datos <- encuesta_filtrar(datos, entidades, fila$entidad, proyecto, viviendas)
    }
    con_atributos(datos, intersect(encuesta_partes(fila$llave), names(datos)))
  })
  resultado <- if (length(leidas) == 1) leidas[[1]] else con_atributos(leidas, lapply(leidas, attr, "llave"))
  if (!is.null(nota)) {
    attr(resultado, "nota") <- nota
  }
  resultado
}

# Flujo de las encuestas con una base por edicion ------------------------------

# Lo que hacen enadid(), enasem(), endutih() y enif() con sus argumentos: los validan sin descargar
# nada y leen las tablas pedidas. Lo propio de cada encuesta:
#   ajustar     Lo que hace a una tabla ya leida: ver encuesta_leer().
#   tema        De que trata la tabla que une, y lo que es cada una de sus filas: ver
#   unidad      encuesta_avisar_union().
#   pista       La frase que agrega al error de `tabla`: ver encuesta_validar_tabla().
#   nota        La que agrega al error de `year`: ver validar_year().
#   avisar      Lo que dice al terminar. Recibe el resultado, las tablas pedidas y el año.
encuesta_obtener <- function(proyecto, year, estado, tabla, ajustar = identity, tema = NULL, unidad = "persona",
                             pista = function(escrita, tabla, year) NULL, nota = "",
                             avisar = function(resultado, pedidas, year) NULL) {
  ediciones <- encuesta_ediciones(proyecto)
  de_la_encuesta <- paste("la", toupper(proyecto))
  if (nrow(ediciones) == 0) {
    detener("El registro de bases de datos no tiene los archivos de ", de_la_encuesta, ".")
  }
  year <- validar_year(year, ediciones$year, proyecto, nota = nota)
  edicion <- as.list(ediciones[ediciones$year == year, , drop = FALSE])
  entidades <- encuesta_entidades(estado, proyecto)
  pedidas <- encuesta_validar_tabla(tabla, proyecto, year, pista, tema)
  entidades <- encuesta_elegir_entidades(entidades, proyecto, edicion, de_la_encuesta)
  resultado <- encuesta_leer(proyecto, edicion, pedidas, entidades, ajustar, tema, unidad)
  avisar(resultado, pedidas, year)
  resultado
}
