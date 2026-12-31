# Registro de archivos del INEGI ------------------------------------------------
#
# El sitio del INEGI tiene un servicio (el que usa su propia pagina de
# descargas) que lista los archivos de microdatos de cada proyecto, con su ruta,
# sus formatos y su tamano. Estas funciones lo consultan y arman el registro de
# direcciones de descarga del paquete. El registro se genera con el script
# data-raw/registro.R; las funciones del paquete no dependen de este servicio
# para descargar.
#
# El servicio no esta documentado por el INEGI y puede cambiar sin aviso.

# Direccion del listado de archivos de un proyecto. El servicio separa los
# archivos por tipo de documento: 4 = microdatos, 5 = tabulados, 12 = datos
# abiertos y 6 = directorio de establecimientos. `area` es el area geografica: 0 son los
# archivos de todo el pais y, en casi todos los proyectos, tambien los de las
# entidades. En el directorio, 0 son solo los archivos por actividad; los de cada
# entidad se piden con su clave (1 a 32).
api_url_archivos <- function(id, tipo = 4, area = 0) {
  paste0(
    inegi_base(),
    "/app/api/descarga/componente/descargamasiva/lista/archivoscompaginacion",
    "?tema=0&subtema=0&areaGeografica=", area, "&proyecto=0&anio=0",
    "&tipodocto=", tipo,
    "&agrupacion=VG9kYXM=",
    "&idBiinegi=", id,
    "&desde=1&hasta=5000&textoBuscar=&ordenar=titulo&ingles=0&datosAbiertos=0&orden="
  )
}

# Ruta de la pagina de un proyecto en el sitio del INEGI. Casi todas estan en
# la seccion de programas y se escriben sin ella ("enoe/15ymas", "ccpv/2010").
# La pagina de un proyecto de otra seccion se escribe con su ruta completa,
# empezando con "/": "/investigacion/etoe".
inegi_api_pagina <- function(pagina) {
  pagina <- trimws(as.character(pagina))
  seccion <- if (startsWith(pagina, "/")) "/" else "/programas/"
  paste0(seccion, gsub("^/+|/+$", "", pagina), "/")
}

# Identificador de un proyecto en el servicio de descargas. Se lee de la pagina
# del proyecto (ver inegi_api_pagina()). En algunas paginas el identificador
# viene sin comillas (<menu-gen idm=2937 ...>).
inegi_api_id <- function(pagina) {
  ruta <- inegi_api_pagina(pagina)
  html <- inegi_texto(ruta)
  etiqueta <- regmatches(html, regexpr("<menu-gen[^>]*[ \t\r\n]idm=[\"']?[0-9]+", html))
  if (length(etiqueta) == 0) {
    detener("No se encontr\u00f3 el identificador del proyecto en la p\u00e1gina ", inegi_url(ruta), ".")
  }
  as.integer(sub(".*idm=[\"']?([0-9]+)$", "\\1", etiqueta))
}

# Listado de archivos de un proyecto (microdatos, o el tipo de documento que se
# indique), una fila por archivo y formato.
inegi_api_archivos <- function(id, tipo = 4, area = 0) {
  json <- inegi_texto(api_url_archivos(id, tipo, area))
  registros <- tryCatch(
    jsonlite::fromJSON(json, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!is.list(registros)) {
    detener("El INEGI no devolvi\u00f3 un listado de archivos v\u00e1lido para el proyecto ", id, ".")
  }
  api_a_tabla(registros)
}

# Tamano en texto ("26.1 MB", "1,021 KB") a bytes aproximados.
tamano_a_bytes <- function(tamano) {
  partes <- regmatches(tamano, regexec("^([0-9.,]+) ?(B|KB|MB|GB)$", tamano))
  vapply(partes, function(p) {
    if (length(p) != 3) {
      return(NA_real_)
    }
    factor <- c(B = 1, KB = 1024, MB = 1024^2, GB = 1024^3)[[p[3]]]
    as.numeric(gsub(",", "", p[2], fixed = TRUE)) * factor
  }, numeric(1))
}

# Ruta de un archivo como la pide el sitio. En el listado del censo CNGSPSPE hay 66
# rutas con "\" en lugar de "/" (edicion 2020) y cuatro con un espacio en el nombre del
# archivo (2012 y 2016). Los navegadores las arreglan solos; el paquete las pide como
# estan en el registro (comprobado con los 70 archivos el 28 de diciembre de 2026).
registro_ruta <- function(ruta) {
  ruta <- sub("^/+", "/", gsub("\\", "/", ruta, fixed = TRUE))
  gsub(" ", "%20", ruta, fixed = TRUE)
}

# Convierte la respuesta del servicio en una tabla. Cada registro del servicio
# describe un archivo con uno o varios formatos, por ejemplo
#   formato   = "_csv.zip&384 KB&SIN_ESTANDAR|_dbf.zip&355 KB&SIN_ESTANDAR|"
#   extension = "csv|dbf|"
# y la direccion de descarga es /contenidos + pathLogico + el sufijo del formato.
api_a_tabla <- function(registros) {
  filas <- lapply(registros, function(registro) {
    campo <- function(nombre) {
      valor <- registro[[nombre]]
      if (is.null(valor)) "" else as.character(valor)
    }
    partes <- strsplit(strsplit(campo("formato"), "|", fixed = TRUE)[[1]], "&", fixed = TRUE)
    partes <- partes[lengths(partes) > 0]
    if (length(partes) == 0) {
      return(NULL)
    }
    sufijo <- vapply(partes, function(p) p[1], character(1))
    tamano <- vapply(partes, function(p) if (length(p) >= 2) p[2] else NA_character_, character(1))
    tamano <- gsub(" +", " ", trimws(tamano))

    extension <- strsplit(campo("extension"), "|", fixed = TRUE)[[1]]
    formato <- if (length(extension) == length(sufijo)) {
      extension
    } else {
      sub("^[._]", "", sub("\\.zip$", "", sufijo))
    }

    ruta <- registro_ruta(campo("pathLogico"))
    enlace <- campo("url")
    url <- if (nzchar(ruta)) {
      paste0(inegi_base(), "/contenidos", ruta, sufijo)
    } else if (nzchar(enlace)) {
      rep(inegi_url(enlace), length(sufijo))
    } else {
      rep(NA_character_, length(sufijo))
    }

    anio <- regmatches(campo("anioInformacion"), regexpr("[0-9]{4}", campo("anioInformacion")))
    data.frame(
      id_archivo = campo("idArchivo"),
      titulo = campo("titulo"),
      descripcion = campo("descripcion"),
      anio = if (length(anio) == 1) as.integer(anio) else NA_integer_,
      formato = formato,
      sufijo = sufijo,
      tamano = tamano,
      bytes = tamano_a_bytes(tamano),
      ruta = ruta,
      url = url,
      stringsAsFactors = FALSE
    )
  })
  filas <- filas[!vapply(filas, is.null, logical(1))]
  if (length(filas) == 0) {
    return(data.frame(
      id_archivo = character(), titulo = character(), descripcion = character(),
      anio = integer(), formato = character(), sufijo = character(),
      tamano = character(), bytes = numeric(), ruta = character(),
      url = character(), stringsAsFactors = FALSE
    ))
  }
  tabla <- do.call(rbind, filas)
  rownames(tabla) <- NULL
  tabla
}

# Listado del directorio de establecimientos (tipo 6). No es un programa del INEGI,
# asi que no tiene identificador (el servicio usa 0): se arma con 33 consultas,
# la de los archivos por actividad y la de cada entidad.
inegi_api_directorio <- function(pausa = 0) {
  areas <- lapply(0:32, function(area) {
    if (area > 0) {
      Sys.sleep(pausa)
    }
    tabla <- inegi_api_archivos(0, 6, area)
    if (nrow(tabla) == 0) {
      detener("el INEGI no lista archivos del directorio para el \u00e1rea geogr\u00e1fica ", area)
    }
    tabla
  })
  do.call(rbind, areas)
}

# Tipos de documento de un proyecto, como numeros: "4|12" pasa a ser c(4, 12).
registro_tipos <- function(tipos) {
  tipos <- as.character(tipos)
  if (length(tipos) != 1 || is.na(tipos) || !nzchar(trimws(tipos))) {
    return(4L)
  }
  numeros <- suppressWarnings(as.integer(strsplit(tipos, "|", fixed = TRUE)[[1]]))
  if (length(numeros) == 0 || anyNA(numeros)) {
    detener("`tipos` debe contener tipos de documento separados por \"|\" (por ejemplo, \"4|12\").")
  }
  unique(numeros)
}

# Construye el registro para una lista de proyectos. `proyectos` es una tabla
# con las columnas proyecto, edicion y pagina (ver data-raw/proyectos.csv);
# pagina es la ruta de la pagina del proyecto (ver inegi_api_pagina()). La
# columna opcional `tipos` indica los tipos de documento que se consultan,
# separados por "|" (por ejemplo "4|12"); si falta o esta vacia, solo los
# microdatos (tipo 4). El tipo 6, el del directorio de establecimientos, se
# consulta de otra manera (ver inegi_api_directorio()).
# Si un proyecto falla, continua con los demas y lo reporta en el atributo
# "fallas" del resultado.
registro_construir <- function(proyectos, silencioso = FALSE) {
  necesarias <- c("proyecto", "edicion", "pagina")
  if (!is.data.frame(proyectos) || !all(necesarias %in% names(proyectos))) {
    detener("`proyectos` debe ser una tabla con las columnas: ", enumerar(necesarias), ".")
  }
  pausa <- getOption("importinegi.pausa", 0.5)
  tablas <- list()
  fallas <- character()

  for (i in seq_len(nrow(proyectos))) {
    proyecto <- as.character(proyectos$proyecto[i])
    edicion <- suppressWarnings(as.integer(as.character(proyectos$edicion[i])))
    pagina <- as.character(proyectos$pagina[i])
    tipos <- registro_tipos(if ("tipos" %in% names(proyectos)) proyectos$tipos[i] else NA)
    etiqueta <- if (is.na(edicion)) proyecto else paste(proyecto, edicion)

    resultado <- tryCatch({
      directorio <- identical(tipos, 6L)
      id <- if (directorio) 0L else inegi_api_id(pagina)
      tabla <- if (directorio) {
        inegi_api_directorio(pausa)
      } else {
        do.call(rbind, lapply(tipos, function(tipo) inegi_api_archivos(id, tipo)))
      }
      # Un archivo que aparece en dos listados se registra una vez. El mismo
      # archivo con dos titulos (el INEGI lo lista asi en el Censo 2020) se conserva.
      tabla <- tabla[!duplicated(tabla), , drop = FALSE]
      if (nrow(tabla) == 0) {
        detener("el INEGI no lista archivos de microdatos para este proyecto")
      }
      data.frame(proyecto = proyecto, edicion = edicion, id_api = id, tabla,
                 stringsAsFactors = FALSE)
    }, error = function(e) e)

    if (inherits(resultado, "error")) {
      fallas[etiqueta] <- conditionMessage(resultado)
      if (!silencioso) {
        message("  ", etiqueta, ": FALLA. ", conditionMessage(resultado))
      }
    } else {
      tablas[[length(tablas) + 1]] <- resultado
      if (!silencioso) {
        message("  ", etiqueta, ": ", nrow(resultado), " archivos")
      }
    }
    if (i < nrow(proyectos)) {
      Sys.sleep(pausa)
    }
  }

  registro <- if (length(tablas) > 0) {
    do.call(rbind, tablas)
  } else {
    data.frame(proyecto = character(), edicion = integer(), id_api = integer(),
               api_a_tabla(list()), stringsAsFactors = FALSE)
  }
  rownames(registro) <- NULL
  attr(registro, "fallas") <- fallas
  registro
}
