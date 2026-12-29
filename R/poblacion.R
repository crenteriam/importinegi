# Censos, conteos y encuestas de poblacion: motor compartido --------------------
#
# cpv_censo(), cpv_conteo() y cpv_intercensal() usan las funciones de este archivo. El
# trabajo se reparte en tres piezas:
#
#   1. El registro de archivos del INEGI (registro_inegi()) dice que archivos
#      existen, en que formato, cuanto pesan y cual es su direccion.
#   2. Dos tablas del registro dicen que bases de datos tiene cada año, como
#      reconocer sus archivos (poblacion_bases()) y que tablas traen
#      (poblacion_tablas()). Se editan a mano en data-raw cuando el INEGI
#      publica una base nueva o cambia sus descripciones.
#   3. poblacion_obtener() valida los argumentos, descarga, lee, limpia, filtra
#      el nivel de agregacion y combina las entidades.

# Programas de poblacion del INEGI. `funcion` es la funcion del paquete que los
# descarga; con ese nombre aparece el programa en bases_importinegi(). Dentro
# del motor, cada programa conserva su nombre corto ("censo", "conteo",
# "intercensal"). Los años son los que tienen bases en el registro.
poblacion_programas <- function() {
  programas <- list(
    censo = list(
      proyecto = "ccpv",
      nombre = "Censo de Poblaci\u00f3n y Vivienda",
      con_articulo = "al Censo de Poblaci\u00f3n y Vivienda",
      funcion = "cpv_censo"
    ),
    conteo = list(
      proyecto = "ccpv",
      nombre = "Conteo de Poblaci\u00f3n y Vivienda",
      con_articulo = "al Conteo de Poblaci\u00f3n y Vivienda",
      funcion = "cpv_conteo"
    ),
    intercensal = list(
      proyecto = "eic",
      nombre = "Encuesta Intercensal",
      con_articulo = "a la Encuesta Intercensal",
      funcion = "cpv_intercensal"
    )
  )
  bases <- poblacion_bases()
  for (programa in names(programas)) {
    programas[[programa]]$years <- sort(unique(bases$year[bases$programa == programa]))
  }
  programas
}

# Bases de datos de cada programa y año, del registro (poblacion_bases.csv, en
# data-raw). `titulo` es el que muestra bases_importinegi(). `reconoce` es una
# expresion regular que se compara con la descripcion de cada archivo en el
# registro y con el primer segmento de su titulo, ya normalizados (minusculas y
# sin acentos). `ruta`, si no es NA, es una expresion regular que se compara con
# la ruta del archivo: sirve para la Encuesta Intercensal 2015, cuyos titulos
# solo tienen el nombre de la entidad. `ilegible` es el archivo nacional que R no
# puede descomprimir (ver poblacion_zip_ilegibles()).
#
# El titulo de la muestra depende del levantamiento: en el Censo de 1990 y en el
# Conteo de 2005 es un extracto del 10 % de las viviendas del archivo completo;
# en los censos desde 2000, el cuestionario ampliado; en el Conteo de 1995, la
# encuesta del Conteo; en la Encuesta Intercensal, los microdatos de la encuesta.
poblacion_bases <- function() {
  bases <- registro_tabla("poblacion_bases")
  # El registro puede traer programas que solo conoce una version posterior
  bases <- bases[bases$programa %in% c("censo", "conteo", "intercensal"), , drop = FALSE]
  bases$reconoce[bases$reconoce == ""] <- NA_character_
  bases$ruta[bases$ruta == ""] <- NA_character_
  bases <- bases[registro_se_lee(paste0("cpv_", bases$programa), bases$year, bases$base), , drop = FALSE]
  rownames(bases) <- NULL
  bases
}

# Nombre de cada base para los mensajes.
poblacion_nombre_base <- function(base) {
  nombres <- c(
    iter = "los principales resultados por localidad (ITER)",
    ageb = "los resultados por AGEB y manzana urbana",
    muestra = "la muestra",
    localidades = "los resultados sobre localidades",
    entorno = "los resultados sobre el entorno urbano",
    viviendas = "las viviendas habitadas y deshabitadas por localidad",
    resultados = "los principales resultados por localidad de 50 000 y m\u00e1s habitantes"
  )
  # Una base que el registro agregue despues no tiene nombre propio aqui
  ifelse(base %in% names(nombres), unname(nombres[base]), paste0("la base ", comillas(base)))
}

# Tablas de las bases que se publican en varias tablas, con el patron con el
# que se reconoce el archivo de cada una dentro del zip, del registro
# (poblacion_tablas.csv, en data-raw). La primera es la que se descarga por
# omision. NULL significa que la base tiene una sola tabla. Los patrones siguen
# los nombres del INEGI:
#
#   - Conteo de 1995: datgen95 y migint95, datos generales de las personas y
#     migrantes internacionales de la Encuesta del Conteo.
#   - Conteo de 2005: trpmueNN, trvmueNN y trhmueNN, dentro de la carpeta
#     cpv2005_NN_dbf.
#   - Encuesta Intercensal: TR_PERSONA y TR_VIVIENDA en 2015; personas,
#     viviendas y migrantes en 2025. Reconocen los nombres con el prefijo TR_ o
#     sin el.
poblacion_tablas <- function(programa, year, base) {
  tablas <- registro_tabla("poblacion_tablas")
  tablas <- tablas[tablas$programa == programa & tablas$year == year & tablas$base == base, ]
  if (nrow(tablas) == 0) NULL else stats::setNames(tablas$patron, tablas$tabla)
}

# Bases de un programa que tienen varias tablas en algun año.
poblacion_bases_con_tablas <- function(programa) {
  bases <- poblacion_bases()
  bases <- bases[bases$programa == programa, ]
  varias <- vapply(seq_len(nrow(bases)), function(i) {
    !is.null(poblacion_tablas(programa, bases$year[i], bases$base[i]))
  }, logical(1))
  unique(bases$base[varias])
}

# Bases de un programa que mezclan filas de totales con filas de detalle.
poblacion_bases_con_niveles <- function(programa) {
  bases <- unique(poblacion_bases()$base[poblacion_bases()$programa == programa])
  bases[vapply(bases, function(base) !is.null(poblacion_niveles(base)), logical(1))]
}

# "la base "x"" o "las bases "x" y "y"", para los mensajes.
nombrar_bases <- function(bases) {
  if (length(bases) == 1) paste0("la base ", comillas(bases)) else paste0("las bases ", enumerar_y(bases))
}

# Niveles de agregacion de las bases que mezclan filas de totales con filas de
# detalle, del mas agregado al mas detallado. NULL si la base no tiene totales.
poblacion_niveles <- function(base) {
  switch(
    base,
    iter = ,
    viviendas = ,
    resultados = c("nacional", "entidad", "municipio", "localidad"),
    ageb = c("entidad", "municipio", "localidad", "ageb", "manzana"),
    NULL
  )
}

# Marcas que el INEGI escribe en lugar de un dato y que se convierten en NA. En
# los principales resultados de los censos y de los conteos: "*" (dato
# reservado), "N/D" (no disponible) y "N/A", que el INEGI escribe sin
# documentarla en los indicadores que no se pueden calcular porque su divisor
# es cero (relacion hombres-mujeres y promedio de hijos nacidos vivos del ITER
# y del AGEB de 2020). En las localidades, ademas, "NA" (no aplica): en las de
# 2010 marca las variables que no se investigaron en localidades con menos de
# 50 viviendas; "NE" (no especificado) y "NDAI" (no disponible por ausencia de
# informante) se conservan como texto.
# "N/D" es una excepcion a la regla general del paquete, que la conserva como
# texto (decision del autor, 11-dic): en estas bases esta en las columnas de
# indicadores, y conservarla devolveria como texto casi todos los indicadores
# del ITER de 2000, 2010 y 2020, de las localidades de 2010 y del AGEB.
# En los principales resultados por localidad de la Encuesta Intercensal 2025,
# solo "NA" (no aplica). "MI" (no disponible por muestra insuficiente) se
# conserva como texto, como las demas marcas de dato no disponible (regla
# general del paquete; decision del autor, 28-nov, confirmada el 11-dic): por
# eso un indicador que la trae se devuelve como texto.
poblacion_faltantes <- function(base) {
  switch(
    base,
    iter = ,
    ageb = ,
    viviendas = c("*", "N/D", "N/A"),
    localidades = c("*", "N/D", "N/A", "NA"),
    resultados = "NA",
    NULL
  )
}

# Columnas de identificacion de los resultados (claves, nombres y tipo de
# estimacion): en ellas no se buscan las marcas de dato faltante, que solo
# aparecen en los indicadores.
poblacion_identificacion <- function(datos, base) {
  if (base != "resultados") {
    return(NULL)
  }
  grep("^CVE|^NOM_|^ESTIMADOR$", names(datos), value = TRUE, ignore.case = TRUE)
}

# Formatos de archivo que se leen en cada base. Los principales resultados por
# localidad de la Encuesta Intercensal 2025 solo se publican en XLSX.
poblacion_formatos <- function(base) {
  if (base == "resultados") "xlsx" else c("csv", "dbf")
}

# Claves geograficas: nombres con los que aparecen en las tablas y su ancho.
claves_geograficas <- function() {
  list(
    ent = list(nombres = c("ENTIDAD", "ENT", "CVE_ENT"), ancho = 2L),
    mun = list(nombres = c("MUN", "CVE_MUN"), ancho = 3L),
    loc = list(nombres = c("LOC", "CVE_LOC"), ancho = 4L),
    ageb = list(nombres = c("AGEB", "CVE_AGEB"), ancho = 4L),
    mza = list(nombres = c("MZA", "CVE_MZA"), ancho = 3L)
  )
}

# Validacion de argumentos ------------------------------------------------------

poblacion_validar_year <- function(programa, year) {
  programas <- poblacion_programas()
  propios <- programas[[programa]]$years
  disponibles <- paste0("A\u00f1os disponibles en ", programas[[programa]]$funcion, "(): ", enumerar(propios), ".")
  if (is.null(year) || length(year) != 1 || is.na(year)) {
    detener("Falta indicar el a\u00f1o en `year` (un solo valor). ", disponibles)
  }
  numero <- suppressWarnings(as.integer(as.character(year)))
  if (is.na(numero) || !grepl("^[0-9]{4}$", trimws(as.character(year)))) {
    detener("`year = ", comillas(year), "` no es un a\u00f1o. ", disponibles)
  }
  if (!numero %in% propios) {
    otro <- names(programas)[vapply(programas, function(p) numero %in% p$years, logical(1))]
    if (length(otro) == 1) {
      funcion <- programas[[otro]]$funcion
      detener(
        "`year = ", numero, "` corresponde ", programas[[otro]]$con_articulo, ", no ",
        programas[[programa]]$con_articulo,
        if (!is.na(funcion)) paste0(": usa ", funcion, "(", numero, ")"), ". ", disponibles
      )
    }
    registro_exigir_version(programas[[programa]]$funcion, numero)
    detener("`year = ", numero, "` no est\u00e1 disponible. ", disponibles, registro_sello())
  }
  numero
}

poblacion_validar_base <- function(programa, year, base) {
  bases <- poblacion_bases()
  bases <- bases[bases$programa == programa, ]
  if (!is.character(base) || length(base) != 1 || is.na(base)) {
    detener("`base` debe ser el nombre de una base de datos. Opciones: ", enumerar(unique(bases$base)), ".")
  }
  base <- tolower(trimws(base))
  del_year <- bases$base[bases$year == year]
  if (!base %in% del_year) {
    registro_exigir_version(poblacion_programas()[[programa]]$funcion, year, base)
    otros <- bases$year[bases$base == base]
    if (length(otros) > 0) {
      detener(
        "La base ", comillas(base), " no existe para ", year, ": el INEGI la publica para ",
        enumerar(otros), ". Bases de ", year, ": ", enumerar(del_year),
        ". Consulta todas con bases_importinegi(\"", poblacion_programas()[[programa]]$funcion, "\")."
      )
    }
    detener(
      "`base = ", comillas(base), "` no es una opci\u00f3n v\u00e1lida. Bases de ", year, ": ",
      enumerar(del_year), ". Consulta todas con bases_importinegi(\"", poblacion_programas()[[programa]]$funcion, "\")."
    )
  }
  base
}

# Devuelve los nombres de las tablas pedidas, sin repetir y en el orden en que
# se pidieron (NA si la base tiene una sola tabla). Sin `tabla`, la primera de
# la base.
poblacion_validar_tabla <- function(programa, year, base, tabla) {
  tablas <- poblacion_tablas(programa, year, base)
  if (is.null(tablas)) {
    if (!is.null(tabla)) {
      if (base %in% poblacion_bases_con_tablas(programa)) {
        detener("La base ", comillas(base), " de ", year, " se publica en una sola tabla: omite el argumento `tabla`.")
      }
      detener(
        "`tabla` solo se usa con ", nombrar_bases(poblacion_bases_con_tablas(programa)),
        "; la base ", comillas(base), " tiene una sola tabla."
      )
    }
    return(NA_character_)
  }
  if (is.null(tabla)) {
    return(names(tablas)[1])
  }
  if (!is.character(tabla) || length(tabla) == 0 || anyNA(tabla)) {
    detener("`tabla` debe ser una o varias de estas opciones: ", enumerar(names(tablas)), ".")
  }
  pedidas <- vapply(tolower(trimws(tabla)), function(valor) {
    validar_opcion(valor, names(tablas), "tabla")
  }, character(1), USE.NAMES = FALSE)
  unique(pedidas)
}

# Aviso de la tabla que se descarga cuando no se indica `tabla` en una base
# que se publica en varias.
poblacion_avisar_tabla <- function(programa, year, base, tabla) {
  otras <- setdiff(names(poblacion_tablas(programa, year, base)), tabla)
  message(
    "No indicaste `tabla`: se descarga ", comillas(tabla), ". Otras tablas de la base ", comillas(base),
    " de ", year, ": ", enumerar(otras), "."
  )
}

# Varios textos en uno, para los mensajes: "a, b y c".
unir_y <- function(textos) {
  if (length(textos) < 2) {
    return(paste(textos, collapse = ""))
  }
  ultimo <- textos[length(textos)]
  # Antes del sonido i se escribe "e": "delfftip" e "infcomti"
  sonido_i <- grepl("^\"?h?[i\u00ed]", tolower(ultimo)) && !grepl("^\"?hi[ae]", tolower(ultimo))
  paste(paste(textos[-length(textos)], collapse = ", "), if (sonido_i) "e" else "y", ultimo)
}

# Lista entre comillas unida con "y": "a", "b" y "c".
enumerar_y <- function(opciones) {
  unir_y(vapply(as.list(opciones), comillas, character(1)))
}

# Devuelve los niveles pedidos, "todos", o NULL si la base no tiene niveles.
poblacion_validar_nivel <- function(programa, base, nivel) {
  niveles <- poblacion_niveles(base)
  if (is.null(niveles)) {
    if (!is.null(nivel)) {
      detener(
        "`nivel` solo se usa con ", nombrar_bases(poblacion_bases_con_niveles(programa)), "; la base ",
        comillas(base), " no mezcla totales con filas de detalle."
      )
    }
    return(NULL)
  }
  if (is.null(nivel)) {
    return(niveles[length(niveles)])
  }
  if (!is.character(nivel) || length(nivel) == 0 || anyNA(nivel)) {
    detener("`nivel` debe ser \"todos\" o uno o varios de: ", enumerar(niveles), ".")
  }
  nivel <- unique(tolower(trimws(nivel)))
  if (identical(nivel, "todos")) {
    return("todos")
  }
  ajenos <- setdiff(nivel, niveles)
  if (length(ajenos) > 0) {
    detener(
      "`nivel = ", enumerar(ajenos), "` no es una opci\u00f3n v\u00e1lida para la base ", comillas(base),
      ". Opciones: ", enumerar(niveles), ", o \"todos\"."
    )
  }
  nivel
}

# Archivos en el registro -------------------------------------------------------

# Archivos de una base en el registro: una fila por entidad, con su clave
# ("00" para el archivo nacional), formato, tamano y direccion. Si la base se
# publica en CSV y en DBF se prefiere el CSV.
poblacion_archivos <- function(programa, year, base) {
  bases <- poblacion_bases()
  regla <- bases[bases$programa == programa & bases$year == year & bases$base == base, ]
  vacio <- data.frame(clave = character(), formato = character(), tamano = character(),
                      bytes = numeric(), url = character(), stringsAsFactors = FALSE)
  if (nrow(regla) != 1) {
    return(vacio)
  }
  proyecto <- poblacion_programas()[[programa]]$proyecto
  registro <- registro_inegi()
  filas <- registro[
    registro$proyecto == proyecto & !is.na(registro$edicion) & registro$edicion == year &
      registro$formato %in% poblacion_formatos(base),
  ]

  # El registro describe los archivos de cuatro formas:
  #   censos y conteos hasta 2010: titulo "Bases de datos|<entidad>" y la base
  #     en la descripcion;
  #   Censo 2020 y Encuesta Intercensal 2025: titulo
  #     "<base>|...|Bases de datos|<entidad>";
  #   Encuesta Intercensal 2015: titulo con solo el nombre de la entidad (a
  #     veces con espacios de no separacion); la base se reconoce por la ruta;
  #   bases con un solo archivo, nacional: titulo "<base>|Base de datos".
  # La base se reconoce en la descripcion o en el primer segmento del titulo.
  # Solo se conservan los archivos cuyo penultimo segmento es "Bases de datos",
  # o cuyo ultimo segmento lo es (archivo nacional): asi se descartan la
  # documentacion y las bases de ejemplo, que no contienen datos reales.
  partes <- lapply(strsplit(filas$titulo, "|", fixed = TRUE), trimws, whitespace = "[\\h\\v]")
  primero <- vapply(partes, function(p) p[1], character(1))
  ultimo <- vapply(partes, function(p) p[length(p)], character(1))
  grupo <- normalizar_texto(vapply(partes, function(p) if (length(p) >= 2) p[length(p) - 1] else "", character(1)))
  de_datos <- "^bases? de datos$|^microdatos$|^datos abiertos$"
  sin_entidad <- grepl(de_datos, normalizar_texto(ultimo))
  entidad <- ifelse(sin_entidad, "nacional", ultimo)
  por_texto <- if (is.na(regla$reconoce)) {
    rep(FALSE, nrow(filas))
  } else {
    grepl(regla$reconoce, normalizar_texto(paste(filas$descripcion, primero))) &
      (grepl(de_datos, grupo) | sin_entidad)
  }
  por_ruta <- if (is.na(regla$ruta)) rep(FALSE, nrow(filas)) else grepl(regla$ruta, filas$ruta)
  es_datos <- por_texto | por_ruta
  filas <- filas[es_datos, ]
  entidad <- entidad[es_datos]

  nombres <- unique(entidad)
  claves <- vapply(nombres, function(nombre) {
    tryCatch(estado_clave(nombre), error = function(e) NA_character_)
  }, character(1))
  filas$clave <- unname(claves[match(entidad, nombres)])
  filas <- filas[!is.na(filas$clave), ]
  if (nrow(filas) == 0) {
    return(vacio)
  }

  cobertura <- tapply(filas$clave, filas$formato, function(x) length(unique(x)))
  formato <- if ("csv" %in% names(cobertura) && cobertura[["csv"]] >= max(cobertura)) "csv" else names(which.max(cobertura))
  filas <- filas[filas$formato == formato, ]
  filas <- filas[!duplicated(filas$clave), ]
  filas <- filas[order(filas$clave), ]
  filas$url <- registro_url(filas)
  # Un archivo nacional que R no puede descomprimir no se usa si la base tiene
  # tambien los archivos por entidad: "nacional" se arma con ellos.
  ilegible <- filas$clave == "00" & basename(filas$url) %in% poblacion_zip_ilegibles()
  if (any(ilegible) && !all(filas$clave == "00")) {
    filas <- filas[!ilegible, ]
  }
  rownames(filas) <- NULL
  filas[, c("clave", "formato", "tamano", "bytes", "url")]
}

# Archivos nacionales que utils::unzip() no puede abrir porque el INEGI los
# comprimio con Deflate64 (metodo 9 del formato zip); R solo abre Deflate
# (metodo 8) y los archivos sin comprimir. Estan en la columna `ilegible` de
# poblacion_bases.csv, en data-raw. De los 23 zip del registro en Deflate64, uno
# solo es de un formato que el paquete lee: el archivo nacional de la muestra del
# Censo 2020 (464 MB). Los archivos de las 32 entidades de la misma muestra (466
# MB en total) estan en Deflate y traen los mismos registros, asi que "nacional"
# se arma con ellos. Si el INEGI vuelve a publicar el archivo en Deflate, basta
# quitarlo del CSV: lo avisa la prueba en vivo que lee su indice
# (tests/testthat/test-en-vivo-cpv_censo.R).
poblacion_zip_ilegibles <- function() {
  ilegibles <- registro_tabla("poblacion_bases")$ilegible
  ilegibles[nzchar(ilegibles)]
}

# Claves de las entidades pedidas en `estado`, ya verificadas contra los
# archivos que existen para la base. "nacional" es todo el pais: el archivo
# nacional o, si el INEGI publica la base solo por entidad, todas las
# entidades, que despues se combinan en una sola tabla. Si la base solo tiene
# archivo nacional, se aceptan las entidades: poblacion_obtener() descarga ese
# archivo y conserva sus filas.
poblacion_claves <- function(estado, archivos, descripcion) {
  entidades <- setdiff(archivos$clave, "00")
  claves <- estados_claves(estado)

  if ("00" %in% claves && !"00" %in% archivos$clave) {
    return(entidades)
  }
  faltan <- setdiff(claves, archivos$clave)
  if (length(faltan) > 0 && !identical(archivos$clave, "00")) {
    tabla <- inegi_estados()
    detener(
      "El registro de bases de datos no tiene el archivo de ", descripcion, " para: ",
      enumerar(tabla$nombre[match(faltan, tabla$clave)]), "."
    )
  }
  claves
}

# Entidad que se descarga cuando no se indica `estado`: todo el pais, salvo en
# la muestra, en el entorno urbano y en las bases sin archivo nacional, donde
# se descarga solo Aguascalientes para no hacer sin pedirlo una descarga
# grande. El entorno urbano de 2020 tiene archivo nacional, pero su tabla de
# vialidades tiene cerca de 8 millones de filas.
poblacion_estado_omision <- function(base, archivos) {
  if (base %in% c("muestra", "entorno") || !"00" %in% archivos$clave) "01" else "00"
}

# Aviso de que se descarga Aguascalientes por omision, con el tamaño de la
# descarga de todo el pais.
poblacion_avisar_omision <- function(base, archivos) {
  nacional <- archivos$clave == "00"
  detalle <- if (any(nacional)) {
    paste0("archivo nacional de ", tamano_texto(archivos$bytes[nacional]))
  } else {
    paste0(sum(!nacional), " archivos, ", tamano_texto(archivos$bytes[!nacional]), " en total")
  }
  descarga <- if (base == "muestra") {
    "se descarga la muestra de Aguascalientes"
  } else {
    "se descargan los datos de Aguascalientes"
  }
  message("No indicaste `estado`: ", descarga, ". Para todo el pa\u00eds usa estado = \"nacional\" (", detalle, ").")
}

# Lectura -----------------------------------------------------------------------

# Elige, dentro de la carpeta descomprimida, el archivo que contiene la tabla.
# Los zip de datos abiertos traen ademas el diccionario, los catalogos y los
# metadatos; esos archivos se descartan. Si la tabla aparece varias veces, se
# prefiere la que esta menos anidada: algunos zip traen dentro, por error, el
# zip de otra entidad (en la muestra del Conteo 1995, el de Chiapas trae el de
# Guerrero y el de Chihuahua, el de Guanajuato), que se descomprime en una
# carpeta. Si aun quedan varias copias identicas, se usa la primera.
# `archivo` es el nombre del zip, para los mensajes.
poblacion_elegir_tabla <- function(carpeta, formato, patron = NULL, tabla = NA_character_, archivo = NULL) {
  candidatos <- buscar_archivos(carpeta, extension = formato, exigir = TRUE)
  relativa <- tolower(substring(candidatos, nchar(carpeta) + 2))
  en_conjunto <- grepl("conjunto_de_datos", relativa, fixed = TRUE)
  if (any(en_conjunto)) {
    candidatos <- candidatos[en_conjunto]
  } else {
    de_apoyo <- grepl("diccionario|catalogo|metadato", relativa)
    if (!all(de_apoyo)) {
      candidatos <- candidatos[!de_apoyo]
    }
  }
  encontrados <- candidatos
  if (!is.null(patron)) {
    encontrados <- candidatos[grepl(patron, basename(candidatos), ignore.case = TRUE)]
  }
  if (length(encontrados) > 1) {
    relativas <- substring(encontrados, nchar(carpeta) + 2)
    profundidad <- lengths(strsplit(relativas, "/", fixed = TRUE))
    encontrados <- encontrados[profundidad == min(profundidad)]
  }
  if (length(encontrados) > 1 && length(unique(tolower(basename(encontrados)))) == 1 &&
      length(unique(unname(tools::md5sum(encontrados)))) == 1) {
    encontrados <- encontrados[1]
  }
  if (length(encontrados) != 1) {
    detener(
      if (length(encontrados) == 0) "No se encontr\u00f3" else "Se encontr\u00f3 m\u00e1s de un archivo para",
      if (!is.na(tabla)) paste0(" la tabla ", comillas(tabla)) else " la tabla de datos",
      " en el archivo descargado", if (!is.null(archivo)) paste0(" ", archivo), ", que contiene: ",
      enumerar(substring(candidatos, nchar(carpeta) + 2), maximo = 15), ". ",
      "Es posible que el INEGI haya cambiado el contenido del archivo; puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  encontrados
}

# Descarga un archivo del registro y devuelve su tabla, sin limpiar. Con
# `destino`, el archivo se guarda en esa ruta y se reutiliza si ya existe (ver
# poblacion_leer_entidades()). Los zip se descomprimen y se busca la tabla
# dentro; los XLSX se leen directamente. `silencioso` omite el mensaje de la
# descarga: se usa al leer la segunda tabla y las siguientes de un archivo que
# ya se descargo en la misma llamada.
poblacion_leer <- function(url, formato, tamano = NULL, patron = NULL, tabla = NA_character_,
                           destino = NA_character_, silencioso = FALSE) {
  if (is.na(destino)) {
    archivo <- inegi_descargar(url, tamano = tamano, silencioso = silencioso)
    conservar <- isTRUE(getOption("importinegi.cache", FALSE))
  } else {
    archivo <- inegi_descargar(url, destino = destino, tamano = tamano, silencioso = silencioso, cache = TRUE)
    conservar <- TRUE
  }
  if (!conservar) {
    on.exit(unlink(archivo), add = TRUE)
  }
  if (identical(formato, "xlsx")) {
    return(leer_tabla(archivo))
  }
  carpeta <- poblacion_descomprimir(archivo, formato, patron, nombre = basename(url))
  on.exit(unlink(carpeta, recursive = TRUE), add = TRUE)
  leer_tabla(poblacion_elegir_tabla(carpeta, formato, patron, tabla, archivo = basename(url)))
}

# Descomprime solo el archivo de la tabla pedida, cuando la lista del contenido
# del zip basta para saber cual es: algunos zip traen varias tablas grandes (el
# nacional de la muestra de la Encuesta Intercensal 2025 trae tres) y
# descomprimirlas todas ocuparia varios GB de disco. La eleccion sigue las mismas
# reglas que poblacion_elegir_tabla(). Si el zip trae otros zip o si hay mas de
# un candidato, descomprime todo y poblacion_elegir_tabla() decide.
poblacion_descomprimir <- function(zip, formato, patron = NULL, nombre = basename(zip)) {
  contenido <- tryCatch(utils::unzip(zip, list = TRUE)$Name, error = function(e) character())
  elegido <- poblacion_tabla_en_lista(contenido, formato, patron)
  poblacion_exigir_metodos(zip, if (is.na(elegido)) NULL else match(elegido, contenido), nombre)
  if (is.na(elegido)) {
    return(inegi_descomprimir(zip))
  }
  inegi_descomprimir(zip, anidados = FALSE, archivos = elegido)
}

# Se detiene, con un error de la clase "importinegi_metodo_zip", si lo que se
# va a descomprimir usa un metodo que utils::unzip() no abre (solo abre los
# metodos 0 y 8). Sin esta revision, utils::unzip() dice que el archivo esta
# dañado. `posiciones` son las entradas del zip que se van a extraer (NULL:
# todas) y `nombre`, el nombre del archivo del INEGI, para el mensaje. Si el
# indice no se puede leer, no se detiene: lo hara la descompresion.
poblacion_exigir_metodos <- function(zip, posiciones = NULL, nombre = basename(zip)) {
  indice <- tryCatch(zip_indice_local(zip), error = function(e) NULL)
  if (is.null(indice) || nrow(indice) == 0) {
    return(invisible(TRUE))
  }
  if (!is.null(posiciones)) {
    indice <- indice[posiciones[!is.na(posiciones) & posiciones <= nrow(indice)], ]
  }
  ajenos <- indice[!indice$metodo %in% c(0, 8), ]
  if (nrow(ajenos) == 0) {
    return(invisible(TRUE))
  }
  mensaje <- paste0(
    "R no puede descomprimir ", enumerar(basename(ajenos$nombre), maximo = 6), " de ", nombre,
    ": el INEGI lo comprimi\u00f3 con ", zip_metodo(ajenos$metodo[1]), ", un m\u00e9todo que utils::unzip() no maneja."
  )
  stop(structure(
    class = c("importinegi_metodo_zip", "error", "condition"),
    list(message = mensaje, call = NULL)
  ))
}

# Ruta, dentro de la lista del contenido de un zip, del unico archivo que puede
# tener la tabla, o NA si no se puede decidir sin descomprimir.
poblacion_tabla_en_lista <- function(contenido, formato, patron = NULL) {
  if (length(contenido) == 0 || any(grepl("\\.zip$", contenido, ignore.case = TRUE))) {
    return(NA_character_)
  }
  candidatos <- contenido[tolower(tools::file_ext(contenido)) %in% tolower(formato)]
  relativa <- tolower(candidatos)
  en_conjunto <- grepl("conjunto_de_datos", relativa, fixed = TRUE)
  if (any(en_conjunto)) {
    candidatos <- candidatos[en_conjunto]
  } else {
    de_apoyo <- grepl("diccionario|catalogo|metadato", relativa)
    if (!all(de_apoyo)) {
      candidatos <- candidatos[!de_apoyo]
    }
  }
  if (!is.null(patron)) {
    candidatos <- candidatos[grepl(patron, basename(candidatos), ignore.case = TRUE)]
  }
  if (length(candidatos) > 1) {
    profundidad <- lengths(strsplit(candidatos, "/", fixed = TRUE))
    candidatos <- candidatos[profundidad == min(profundidad)]
  }
  if (length(candidatos) == 1) candidatos else NA_character_
}

# Ruta en la carpeta temporal de la sesion donde se guarda cada archivo de una
# descarga de varios archivos.
ruta_reintento <- function(url) {
  relativa <- gsub("[^A-Za-z0-9._/-]", "_", sub("^https?://[^/]+/", "", url))
  file.path(tempdir(), "importinegi", "descargas", relativa)
}

# Texto que se agrega al error de una descarga de varios archivos cuando ya hay
# archivos guardados en la carpeta temporal de la sesion.
aviso_reintento <- function(guardados) {
  paste0(
    if (guardados == 1) {
      "El archivo que ya se descarg\u00f3 se conserva"
    } else {
      paste0("Los ", guardados, " archivos que ya se descargaron se conservan")
    },
    " durante esta sesi\u00f3n de R: si repites la llamada, solo se descargar\u00e1n los que faltan."
  )
}

# Descarga y lee los archivos seleccionados. Si son varios y uno falla, los que
# ya se descargaron se conservan en la carpeta temporal de la sesion, para que
# al repetir la llamada solo se descarguen los que faltan; si todos se leen
# bien, se borran. Con la copia local activada (importinegi.cache) se usa esa
# copia.
#
# Cuando la llamada pide varias tablas, esta funcion se usa una vez por tabla
# con los mismos archivos: `guardar` los conserva en la carpeta temporal de la
# sesion entre una tabla y la siguiente, para descargar cada archivo una sola
# vez; `primera` indica que es la primera tabla (en las demas no se repiten los
# mensajes de descarga) y `ultima`, que al terminar se borran los archivos.
poblacion_leer_entidades <- function(seleccion, patron, tabla, guardar = FALSE, primera = TRUE, ultima = TRUE) {
  varios <- (nrow(seleccion) > 1 || guardar) && !isTRUE(getOption("importinegi.cache", FALSE))
  destinos <- if (varios) ruta_reintento(seleccion$url) else rep(NA_character_, nrow(seleccion))
  tablas <- vector("list", nrow(seleccion))
  for (i in seq_len(nrow(seleccion))) {
    tablas[[i]] <- tryCatch(
      poblacion_leer(
        seleccion$url[i], seleccion$formato[i], tamano = seleccion$tamano[i],
        patron = patron, tabla = tabla, destino = destinos[i], silencioso = !primera
      ),
      error = function(e) {
        guardados <- if (varios) sum(file.exists(destinos)) else 0L
        if (guardados == 0) {
          stop(e)
        }
        detener(conditionMessage(e), " ", aviso_reintento(guardados))
      }
    )
  }
  if (varios && ultima) {
    unlink(destinos)
  }
  tablas
}

# Deja las tablas de varias entidades con las mismas columnas, en el mismo
# orden y del mismo tipo, para poder unirlas. Las columnas que faltan en alguna
# entidad se llenan con NA; una columna que llega como numero en una entidad y
# como texto en otra queda como texto en todas.
armonizar_tablas <- function(tablas) {
  if (length(tablas) < 2) {
    return(tablas)
  }
  columnas <- unique(unlist(lapply(tablas, names)))
  distintas <- !all(vapply(tablas, function(t) identical(names(t), columnas), logical(1)))
  if (distintas) {
    warning(
      "Las tablas de las entidades no tienen las mismas columnas; ",
      "las que faltan en alguna entidad se llenaron con NA.",
      call. = FALSE
    )
    tablas <- lapply(tablas, function(t) {
      for (columna in setdiff(columnas, names(t))) {
        t[[columna]] <- NA
      }
      t[, columnas, drop = FALSE]
    })
  }
  for (columna in columnas) {
    es_texto <- vapply(tablas, function(t) is.character(t[[columna]]), logical(1))
    if (any(es_texto) && !all(es_texto)) {
      for (i in which(!es_texto)) {
        tablas[[i]][[columna]] <- as.character(tablas[[i]][[columna]])
      }
    }
  }
  tablas
}

# Pasa a mayusculas los nombres de las columnas. El INEGI los publica en
# mayusculas, con excepciones: en la muestra del Censo 2010, el archivo del
# Estado de Mexico trae "tam_loc" donde los demas traen "TAM_LOC". Se hace
# antes de combinar las entidades, para que la misma columna no quede partida
# en dos. Si dos columnas de una tabla solo se distinguen por las mayusculas,
# sus nombres no se cambian.
nombres_mayusculas <- function(datos) {
  nombres <- toupper(names(datos))
  if (!anyDuplicated(nombres)) {
    names(datos) <- nombres
  }
  datos
}

# Une las tablas, ya armonizadas, de varias entidades.
unir_tablas <- function(tablas) {
  if (length(tablas) == 1) {
    return(tablas[[1]])
  }
  unida <- do.call(rbind, tablas)
  rownames(unida) <- NULL
  unida
}

# Une las tablas de varias entidades. Si no tienen las mismas columnas, las que
# falten se llenan con NA.
combinar_tablas <- function(tablas) {
  unir_tablas(armonizar_tablas(tablas))
}

# Claves geograficas y niveles --------------------------------------------------

# Nombre de la columna que contiene una clave geografica, o NA si no existe.
columna_clave <- function(datos, tipo) {
  nombres <- claves_geograficas()[[tipo]]$nombres
  posicion <- match(nombres, toupper(names(datos)))
  posicion <- posicion[!is.na(posicion)]
  if (length(posicion) == 0) NA_character_ else names(datos)[posicion[1]]
}

# Completa una clave con ceros a la izquierda ("9" o 9 pasan a ser "09").
rellenar_clave <- function(valores, ancho) {
  if (is.numeric(valores)) {
    texto <- rep(NA_character_, length(valores))
    presentes <- !is.na(valores)
    texto[presentes] <- formatC(as.integer(valores[presentes]), width = ancho, flag = "0", format = "d")
    return(texto)
  }
  valores <- trimws(as.character(valores))
  cortos <- !is.na(valores) & nzchar(valores) & nchar(valores) < ancho
  valores[cortos] <- paste0(strrep("0", ancho - nchar(valores[cortos])), valores[cortos])
  valores
}

# Deja las claves geograficas como texto del ancho que usa el INEGI. En los
# principales resultados por localidad de la Encuesta Intercensal, la clave
# integrada CVEGEO tiene siempre 9 digitos (entidad, municipio y localidad).
poblacion_normalizar_claves <- function(datos, base = NULL) {
  claves <- claves_geograficas()
  for (tipo in names(claves)) {
    columna <- columna_clave(datos, tipo)
    if (!is.na(columna)) {
      datos[[columna]] <- rellenar_clave(datos[[columna]], claves[[tipo]]$ancho)
    }
  }
  integrada <- match("CVEGEO", toupper(names(datos)))
  if (identical(base, "resultados") && !is.na(integrada)) {
    datos[[integrada]] <- rellenar_clave(datos[[integrada]], 9L)
  }
  datos
}

# Nivel de agregacion de cada fila. El INEGI identifica los totales con claves
# en ceros: municipio "000" para el total de la entidad, localidad "0000" para
# el del municipio, AGEB "0000" para el de la localidad y manzana "000" para el
# del AGEB. Se marcan como "agregado" las filas que reunen varias localidades:
# en el ITER, las localidades "9998" y "9999" (localidades de una y de dos
# viviendas); en los principales resultados por localidad de la Encuesta
# Intercensal, el municipio "997" con la localidad "9997" (localidades de
# menos de 50 000 habitantes de cada entidad).
#
# Devuelve NULL si la tabla no tiene las columnas de claves esperadas.
poblacion_clasificar_nivel <- function(datos, base) {
  tipos <- if (base == "ageb") c("ent", "mun", "loc", "ageb", "mza") else c("ent", "mun", "loc")
  columnas <- vapply(tipos, function(tipo) columna_clave(datos, tipo), character(1))
  if (anyNA(columnas)) {
    return(NULL)
  }
  cero <- function(tipo) {
    valores <- datos[[columnas[[tipo]]]]
    !is.na(valores) & grepl("^0+$", valores)
  }
  if (base == "ageb") {
    nivel <- rep("manzana", nrow(datos))
    nivel[cero("mza")] <- "ageb"
    nivel[cero("mza") & cero("ageb")] <- "localidad"
    nivel[cero("mza") & cero("ageb") & cero("loc")] <- "municipio"
    nivel[cero("mza") & cero("ageb") & cero("loc") & cero("mun")] <- "entidad"
  } else {
    nivel <- rep("localidad", nrow(datos))
    nivel[cero("loc")] <- "municipio"
    nivel[cero("loc") & cero("mun")] <- "entidad"
    nivel[cero("loc") & cero("mun") & cero("ent")] <- "nacional"
    nivel[datos[[columnas[["loc"]]]] %in% c("9998", "9999")] <- "agregado"
    nivel[datos[[columnas[["mun"]]]] %in% "997" & datos[[columnas[["loc"]]]] %in% "9997"] <- "agregado"
  }
  nivel
}

# Conserva las filas de los niveles pedidos. `explicito` es FALSE si no se indico
# `nivel`: entonces quedan solo las de mayor detalle y un mensaje lo dice.
poblacion_filtrar_nivel <- function(datos, year, base, nivel, explicito) {
  if (identical(nivel, "todos")) {
    return(datos)
  }
  clasificacion <- poblacion_clasificar_nivel(datos, base)
  if (is.null(clasificacion)) {
    if (explicito) {
      detener(
        "No se puede filtrar por `nivel`: la tabla no tiene las columnas de claves geogr\u00e1ficas ",
        "esperadas. Columnas: ", enumerar(names(datos), maximo = 12), ". Usa nivel = \"todos\"."
      )
    }
    warning(
      "No se identificaron las claves geogr\u00e1ficas de la tabla, as\u00ed que se devuelven todas ",
      "las filas, incluidas las de totales.",
      call. = FALSE
    )
    return(datos)
  }
  conservar <- clasificacion %in% nivel
  if (!explicito && !all(conservar)) {
    poblacion_avisar_nivel(year, base, clasificacion[!conservar])
  }
  datos[conservar, , drop = FALSE]
}

# Avisa que filas se quitaron porque no se indico `nivel`: siempre se dice cuando
# una tabla no se devuelve como la publica el INEGI (regla A-11; decision del
# autor, 26-dic-2026). `quitadas` es el nivel de cada una de esas filas, de
# poblacion_clasificar_nivel().
poblacion_avisar_nivel <- function(year, base, quitadas) {
  totales <- c(
    nacional = "del pa\u00eds", entidad = "por entidad", municipio = "por municipio", localidad = "por localidad",
    ageb = "por AGEB",
    agregado = if (base == "resultados") {
      "de las localidades de menos de 50,000 habitantes"
    } else {
      "de las localidades de una y de dos viviendas"
    }
  )
  una <- length(quitadas) == 1
  cuantas <- format(length(quitadas), big.mark = ",", decimal.mark = ".")
  message(
    "No indicaste `nivel`: se devuelven solo ", if (base == "ageb") "las manzanas" else "las localidades", ". ",
    if (una) "Se quit\u00f3 1 fila" else paste("Se quitaron", cuantas, "filas"),
    " que el INEGI publica en la base ", comillas(base), " de ", year, ": los totales ",
    unir_y(totales[names(totales) %in% quitadas]), ". Para ", if (una) "conservarla" else "conservarlas",
    " usa nivel = \"todos\"."
  )
}

# Conserva las filas de las entidades indicadas (claves de dos digitos). Se usa
# en las bases que solo tienen archivo nacional.
poblacion_filtrar_entidades <- function(datos, entidades) {
  columna <- columna_clave(datos, "ent")
  if (is.na(columna)) {
    detener(
      "No se pueden conservar las filas de las entidades pedidas: la tabla no tiene la clave ",
      "de la entidad. Columnas: ", enumerar(names(datos), maximo = 12), ". Usa estado = \"nacional\"."
    )
  }
  datos[datos[[columna]] %in% entidades, , drop = FALSE]
}

# Tipos de las columnas -----------------------------------------------------------

# Columnas que se conservan como texto aunque solo contengan numeros: las claves
# geograficas, los identificadores de vivienda, hogar y persona, las variables
# del diseño de la muestra y las coordenadas, que el INEGI escribe en grados,
# minutos y segundos sin separadores ("1023456").
columnas_texto <- function(datos) {
  geograficas <- unlist(lapply(claves_geograficas(), function(clave) clave$nombres), use.names = FALSE)
  otras <- "^ID_|^FOLIO|^NUMVIV$|^LOC50K$|^UPM$|^ESTRATO$|^LONGITUD$|^LATITUD$|^CVEGEO$"
  nombres <- names(datos)
  nombres[toupper(nombres) %in% geograficas | grepl(otras, nombres, ignore.case = TRUE)]
}

# Decide que columnas se convierten a numero, con los valores de todas las
# entidades. En la muestra se convierten tambien las que tienen ceros a la
# izquierda ("008" en la edad, "0012" en el factor de expansion): son
# respuestas codificadas, no claves. La altitud es una medida: es numerica en
# todos los censos, aunque algunos la escriban con ceros a la izquierda
# ("0020").
poblacion_decidir_conversion <- function(tablas, base) {
  decidir_conversion(
    tablas,
    texto = columnas_texto(tablas[[1]]),
    ceros = base == "muestra",
    medidas = "ALTITUD"
  )
}

# Devuelve la altitud como numero en todos los casos. Es una medida, pero el
# INEGI la publica como texto y con dos rarezas: las altitudes bajo el nivel
# del mar llevan el signo despues de los ceros ("00-2" son 2 metros bajo el
# nivel del mar) y algun valor no es un numero ("54O", con la letra O, en una
# localidad del ITER de 1995). Los valores que no se pueden leer pasan a NA,
# con una advertencia que dice de que localidades son. Una altitud sin ningun
# valor (ITER de 1990) queda como numero, toda en NA.
poblacion_altitud <- function(datos) {
  columna <- names(datos)[toupper(names(datos)) == "ALTITUD"]
  if (length(columna) != 1 || !is.character(datos[[columna]])) {
    return(datos)
  }
  texto <- trimws(datos[[columna]])
  texto[!is.na(texto) & !nzchar(texto)] <- NA_character_
  bajo_el_mar <- !is.na(texto) & grepl("^0*-[0-9]+$", texto)
  texto[bajo_el_mar] <- sub("^0*-", "-", texto[bajo_el_mar])
  ilegibles <- which(!is.na(texto) & !grepl("^-?[0-9]+([.][0-9]+)?$", texto))
  if (length(ilegibles) > 0) {
    mostradas <- utils::head(ilegibles, 5)
    partes <- lapply(c("ent", "mun", "loc"), function(tipo) {
      clave <- columna_clave(datos, tipo)
      if (is.na(clave)) NULL else as.character(datos[[clave]][mostradas])
    })
    partes <- partes[!vapply(partes, is.null, logical(1))]
    claves <- if (length(partes) > 0) do.call(paste, c(partes, sep = "-")) else paste("fila", mostradas)
    nombre <- names(datos)[toupper(names(datos)) == "NOM_LOC"]
    if (length(nombre) == 1) {
      claves <- paste(claves, trimws(datos[[nombre]][mostradas]))
    }
    detalle <- paste0(claves, " (\"", texto[mostradas], "\")", collapse = "; ")
    if (length(ilegibles) > length(mostradas)) {
      detalle <- paste0(detalle, " y ", length(ilegibles) - length(mostradas), " m\u00e1s")
    }
    warning(
      "La altitud de ", length(ilegibles), if (length(ilegibles) == 1) " localidad" else " localidades",
      " no es un n\u00famero y se devuelve como NA: ", detalle, ".",
      call. = FALSE
    )
    texto[ilegibles] <- NA_character_
  }
  numero <- as.numeric(texto)
  enteros <- all(is.na(numero) | (numero == floor(numero) & abs(numero) < .Machine$integer.max))
  datos[[columna]] <- if (enteros) as.integer(numero) else numero
  datos
}

# Aviso de los principales resultados por localidad del Conteo 1995: Chiapas
# tiene menos habitantes en el ITER que en los resultados definitivos, y con
# el, el total nacional del archivo. Se muestra cuando la descarga incluye a
# Chiapas o a todo el pais.
poblacion_avisar_iter1995 <- function(programa, year, base, claves) {
  if (programa == "conteo" && year == 1995 && base == "iter" && any(c("00", "07") %in% claves)) {
    message(
      "En el ITER de 1995, Chiapas tiene 3,065,100 habitantes, 519,686 menos que en los resultados ",
      "definitivos del Conteo (3,584,786); por eso el total nacional del archivo es 90,638,604 y no 91,158,290."
    )
  }
  invisible(NULL)
}

# Lee las tablas de las entidades con `leer()` y las prepara: claves
# geograficas, datos faltantes y tipos de las columnas; despues las une. Cada
# entidad se convierte a numero antes de unirlas, para que no esten en memoria
# dos copias completas de los datos (un entero ocupa la mitad que un texto).
# Que columnas se convierten se decide con todas las entidades, de modo que el
# resultado es el mismo que si se unieran primero.
#
# `leer` es una funcion que devuelve la lista de tablas: asi la lista solo
# existe dentro de esta funcion y la memoria de cada tabla original se libera
# en cuanto se convierte.
poblacion_preparar <- function(leer, base) {
  tablas <- armonizar_tablas(lapply(leer(), nombres_mayusculas))
  faltantes <- poblacion_faltantes(base)
  for (i in seq_along(tablas)) {
    tablas[[i]] <- poblacion_normalizar_claves(tablas[[i]], base)
    if (!is.null(faltantes)) {
      identificacion <- poblacion_identificacion(tablas[[i]], base)
      tablas[[i]] <- limpiar_faltantes(tablas[[i]], faltantes, excepto = identificacion)
    }
  }
  if (poblacion_convierte_al_final(base)) {
    return(unir_tablas(tablas))
  }
  conversion <- poblacion_decidir_conversion(tablas, base)
  for (i in seq_along(tablas)) {
    tablas[[i]] <- aplicar_conversion(tablas[[i]], conversion)
  }
  unir_tablas(tablas)
}

# Bases en las que el tipo de las columnas se decide despues de elegir las
# filas de la entidad y del nivel pedidos. En los resultados de la Encuesta
# Intercensal 2025, la marca "MI" (muestra insuficiente) se conserva como texto
# y solo esta en siete municipios: decidir el tipo con las filas que se
# devuelven evita que 253 indicadores sean texto en las llamadas que no
# incluyen esos municipios (las localidades, que son el valor por omision, las
# entidades y el pais).
poblacion_convierte_al_final <- function(base) {
  identical(base, "resultados")
}

# Convierte a numero las columnas numericas de una tabla ya unida.
poblacion_convertir <- function(datos, base) {
  aplicar_conversion(datos, poblacion_decidir_conversion(list(datos), base))
}

# Motor -------------------------------------------------------------------------

poblacion_obtener <- function(programa, year, base, estado, tabla, nivel) {
  nombre_programa <- poblacion_programas()[[programa]]$nombre
  year <- poblacion_validar_year(programa, year)
  base <- poblacion_validar_base(programa, year, base)
  tablas <- poblacion_validar_tabla(programa, year, base, tabla)
  nivel_explicito <- !is.null(nivel)
  nivel <- poblacion_validar_nivel(programa, base, nivel)
  descripcion <- paste0(poblacion_nombre_base(base), " de ", year)

  archivos <- poblacion_archivos(programa, year, base)
  if (nrow(archivos) == 0) {
    detener(
      "El registro de bases de datos (", registro_generado(), ") no incluye los archivos de ", descripcion, " (",
      nombre_programa, "). Puedes reportarlo en https://github.com/crenteriam/importinegi/issues"
    )
  }
  estado_omitido <- is.null(estado)
  if (estado_omitido) {
    estado <- poblacion_estado_omision(base, archivos)
  }
  claves <- poblacion_claves(estado, archivos, descripcion)
  if ("nacional" %in% nivel && !identical(claves, "00")) {
    detener("`nivel = \"nacional\"` solo est\u00e1 en el archivo nacional: usa estado = \"nacional\".")
  }
  # Los avisos de los valores por omision salen cuando todos los argumentos
  # ya se validaron, en el orden de los argumentos
  if (estado_omitido && estado != "00") {
    poblacion_avisar_omision(base, archivos)
  }
  if (is.null(tabla) && !anyNA(tablas)) {
    poblacion_avisar_tabla(programa, year, base, tablas)
  }
  # Si la base solo tiene archivo nacional, se descarga ese archivo y despues
  # se conservan las filas de las entidades pedidas.
  entidades <- NULL
  if (identical(archivos$clave, "00") && !identical(claves, "00")) {
    entidades <- claves
    claves <- "00"
  }
  seleccion <- archivos[match(claves, archivos$clave), ]
  if ("xlsx" %in% seleccion$formato) {
    requiere_paquete("readxl")
  }
  if (!is.null(entidades)) {
    avisar_archivo_nacional(descripcion, entidades, tamano_texto(seleccion$bytes))
  }
  if (nrow(seleccion) > 1) {
    message(
      "Se descargar\u00e1n ", nrow(seleccion), " archivos del INEGI (",
      tamano_texto(seleccion$bytes), " en total)."
    )
  }
  # Medido con la muestra del Censo 2020 de todo el pais (466 MB comprimidos):
  # la tabla de viviendas ocupa 1.6 GB y leerla llego a usar 5 GB; la de
  # personas tiene 15 millones de filas y 91 columnas.
  if (base == "muestra" && sumar_bytes(seleccion$bytes) > 300 * 1024^2) {
    message(
      "Leer esta muestra (", tamano_texto(seleccion$bytes), " comprimidos) puede requerir m\u00e1s memoria ",
      "de la que tienen muchas computadoras. Si solo necesitas algunas entidades, ind\u00edcalas en `estado`."
    )
  }
  if (base == "entorno" && identical(claves, "00")) {
    message(
      "Leer el entorno urbano de todo el pa\u00eds (", tamano_texto(seleccion$bytes), " comprimidos) puede ",
      "requerir m\u00e1s memoria de la que tienen muchas computadoras: la tabla de manzanas ocupa unos 600 MB ",
      "y la de vialidades, m\u00e1s de 2 GB. Si solo necesitas algunas entidades, ind\u00edcalas en `estado`."
    )
  }
  poblacion_avisar_iter1995(programa, year, base, claves)

  # Con varias tablas, cada archivo se descarga una sola vez: se conserva en la
  # carpeta temporal de la sesion mientras se leen sus tablas, una tras otra.
  # Asi cada tabla se lee, se convierte y se une antes de empezar la siguiente,
  # y no estan en memoria las tablas sin convertir de todas a la vez.
  varias <- length(tablas) > 1
  obtener_tabla <- function(tabla, primera, ultima) {
    patron <- if (is.na(tabla)) NULL else poblacion_tablas(programa, year, base)[[tabla]]
    if (!primera) {
      message("Tabla ", comillas(tabla), ": se lee de los archivos ya descargados.")
    }
    leer <- function() {
      poblacion_preparar(function() {
        partes <- poblacion_leer_entidades(
          seleccion, patron, tabla, guardar = varias, primera = primera, ultima = ultima
        )
        lapply(partes, texto_poner_letras, programa = programa, base = base, year = year)
      }, base)
    }
    datos <- tryCatch(leer(), importinegi_metodo_zip = function(e) {
      # El archivo nacional usa un metodo de compresion que R no abre: se arma
      # el pais con los archivos por entidad, si la base los tiene.
      por_entidad <- archivos[archivos$clave != "00", ]
      if (!identical(claves, "00") || !is.null(entidades) || nrow(por_entidad) == 0) {
        detener(conditionMessage(e), " Puedes descomprimir el archivo con otro programa y leer la tabla con R.")
      }
      message(
        conditionMessage(e), " En su lugar se descargan los ", nrow(por_entidad), " archivos por entidad (",
        tamano_texto(por_entidad$bytes), " en total), que traen los mismos datos."
      )
      # El archivo nacional que se guardo para leer varias tablas ya no sirve
      unlink(ruta_reintento(seleccion$url))
      seleccion <<- por_entidad
      leer()
    })
    if (!is.null(entidades)) {
      datos <- poblacion_filtrar_entidades(datos, entidades)
    }
    if (!is.null(nivel)) {
      datos <- poblacion_filtrar_nivel(datos, year, base, nivel, nivel_explicito)
    }
    if (poblacion_convierte_al_final(base)) {
      datos <- poblacion_convertir(datos, base)
    }
    datos <- poblacion_altitud(datos)
    rownames(datos) <- NULL
    attr(datos, "fuente") <- seleccion$url
    datos
  }
  resultado <- vector("list", length(tablas))
  for (i in seq_along(tablas)) {
    resultado[[i]] <- obtener_tabla(tablas[i], primera = i == 1, ultima = i == length(tablas))
  }
  if (!varias) {
    return(resultado[[1]])
  }
  names(resultado) <- tablas
  attr(resultado, "fuente") <- seleccion$url
  resultado
}
