# Censos nacionales de gobierno: motor compartido --------------------------------
#
# El INEGI publica cada censo nacional de gobierno por edicion, modulo y tema.
# Cada tema es un zip con varias tablas, un catalogo por variable codificada y
# un diccionario de datos. Este archivo reune lo que comparten las funciones de
# esos censos: cngmd(), cnge(), cndhe(), cndhf(), cntaippdpe() y cntaippdpf().
#
# Los temas salen del registro de archivos del INEGI: el titulo de cada archivo
# es "Modulo|Tema". Se leen los archivos de datos abiertos (CSV); los DBF solo
# se usan en lo que el INEGI no publica como datos abiertos: los modulos de agua
# potable y de residuos solidos del censo municipal de 2011 y tres tablas del
# censo de derechos humanos estatal de 2017 (gobierno_solo_dbf()).
#
# Lo que cambia de un censo a otro esta en tres funciones: gobierno_programas()
# (siglas de los archivos y primera edicion con indice y diccionario en forma
# de tabla), gobierno_modulos() (los modulos y su titulo, del registro) y
# gobierno_claves() (claves geograficas). Las listas de municipios que el INEGI
# publica por partes estan en gobierno_listas(). Las demas reciben el censo en
# `programa`.

# Programas, modulos y temas ----------------------------------------------------

# Censos de gobierno que descarga el paquete: la funcion y su proyecto en el
# registro. `sufijo` reconoce las siglas del censo con la edicion al final del
# nombre de un archivo ("_cngmd2025", "_cndhe2021"). `documentado` es la primera
# edicion en que el INEGI publica el indice de tablas y el diccionario de datos
# como tablas; antes, el diccionario es un documento.
gobierno_programas <- function() {
  data.frame(
    programa = c("cngmd", "cnge", "cndhe", "cndhf", "cntaippdpe", "cntaippdpf"),
    proyecto = c("cngmd", "cnge", "cndhe", "cndhf", "cntaippdpe", "cntaippdpf"),
    # Una tabla del censo estatal de 2023 lleva un guion bajo de mas
    # ("prospmai_cnge_2023"). Los archivos del registro de datos estadisticos de 2023
    # llevan ademas sus propias siglas ("eds1_8_rdesotaf_cntaippdpf2023")
    sufijo = c("_cng[a-z]+[0-9]{3,4}$", "_cnge_?[0-9]{4}$", "_cndhe[0-9]{4}$", "_cndhf[0-9]{4}$",
               "_cntaippdpe[0-9]{4}$", "(_rdesotaf)?_cntaippdpf[0-9]{4}$"),
    documentado = c(2021L, 2021L, 2020L, 2020L, 2020L, 2020L),
    stringsAsFactors = FALSE
  )
}

# Dato de un censo en gobierno_programas().
gobierno_dato <- function(programa, dato) {
  programas <- gobierno_programas()
  fila <- match(programa, programas$programa)
  if (is.na(fila)) {
    detener("No se reconoce el censo de gobierno \"", programa, "\".")
  }
  programas[[dato]][fila]
}

# Modulos de un censo, en su orden, del registro (gobierno_modulos.csv, en
# data-raw). `patron` reconoce el modulo en el titulo que le da el INEGI, ya
# normalizado (minusculas, sin acentos y sin la numeracion inicial). Los titulos
# cambian de redaccion entre ediciones:
#
#   - CNGMD: "1. Ayuntamiento", "Ayuntamientos y alcaldias".
#   - CNGE: "Servicios periciales" (2022 y 2023) y "Servicios periciales y/o servicio
#     medico forense" (desde 2024).
#   - CNDHF y CNDHE, segundo modulo: "Ejercicio de la funcion en materia de
#     proteccion de derechos humanos" (2017 a 2019), "Proteccion de derechos
#     humanos" (2020) y "Capacitacion, difusion, defensa y proteccion de los
#     derechos humanos" (desde 2021).
#   - CNTAIPPDPF y CNTAIPPDPE: hasta 2019 terminan con el nombre del organismo, y
#     el tercero se escribe con articulo o sin el ("Informacion de sujetos
#     obligados", "Informacion de los sujetos obligados"). El cuarto solo existe en
#     el censo federal de 2023: el registro de datos estadisticos de los sujetos
#     obligados, que el INEGI publica como un tema aparte.
#
# De un censo que el registro no tiene devuelve una tabla sin filas: asi se puede
# comparar con el un registro anterior a ese censo (data-raw/armar.R).
gobierno_modulos <- function(programa) {
  # Se detiene si el paquete no tiene ese censo
  gobierno_dato(programa, "proyecto")
  modulos <- registro_tabla("gobierno_modulos")
  modulos <- modulos[modulos$programa == programa, c("modulo", "patron")]
  rownames(modulos) <- NULL
  modulos
}

# Nombre del archivo de un tema sin lo que no lo distingue: el prefijo
# "conjunto_de_datos_" y las siglas del censo con la edicion. Es el nombre corto
# que muestra bases_importinegi().
gobierno_identificador <- function(archivo, programa = "cngmd") {
  nombre <- tolower(archivo)
  nombre <- sub("^conjunto_de_datos_", "", nombre)
  sub(gobierno_dato(programa, "sufijo"), "", nombre)
}

# Temas de un censo, uno por fila, con su modulo, su titulo, el nombre de su
# archivo y su direccion. En cada edicion y modulo se usan los archivos CSV; si
# el modulo no los tiene, los DBF. Con `dbf = TRUE` devuelve los DBF de todos
# los modulos.
gobierno_temas <- function(programa, year = NULL, dbf = FALSE) {
  programas <- gobierno_programas()
  proyecto <- programas$proyecto[match(programa, programas$programa)]
  modulos <- gobierno_modulos(programa)
  registro <- registro_inegi()
  filas <- registro[registro$proyecto == proyecto & registro$formato %in% c("csv", "dbf"), ]

  partes <- strsplit(filas$titulo, "|", fixed = TRUE)
  # Un titulo que empieza con un año ("2016|Modulo|Tema") dice la edicion del
  # archivo: asi lista el INEGI, en una misma pagina, las ediciones 2016 y 2017
  # de los dos censos de transparencia. Ese año es la edicion del tema.
  con_year <- vapply(partes, function(p) length(p) > 2 && grepl("^[0-9]{4}$", trimws(p[1])), logical(1))
  edicion <- filas$edicion
  edicion[con_year] <- as.integer(vapply(partes[con_year], function(p) trimws(p[1]), character(1)))
  partes[con_year] <- lapply(partes[con_year], function(p) p[-1])
  if (!is.null(year)) {
    elegidas <- edicion %in% year
    filas <- filas[elegidas, ]
    partes <- partes[elegidas]
    edicion <- edicion[elegidas]
  }
  primero <- vapply(partes, function(p) p[1], character(1))
  tema <- vapply(partes, function(p) {
    if (length(p) > 1) paste(p[-1], collapse = "|") else sub("^[0-9]+\\.\\s*", "", p[1])
  }, character(1))
  clave <- sub("^[0-9]+ ", "", normalizar_texto(primero))
  modulo <- rep(NA_character_, nrow(filas))
  for (i in seq_len(nrow(modulos))) {
    modulo[is.na(modulo) & grepl(modulos$patron[i], clave)] <- modulos$modulo[i]
  }

  archivo <- basename(filas$ruta)
  temas <- data.frame(
    year = edicion,
    modulo = modulo,
    tema = trimws(tema),
    base = gobierno_identificador(archivo, programa),
    archivo = archivo,
    formato = filas$formato,
    bytes = filas$bytes,
    tamano = filas$tamano,
    url = registro_url(filas),
    stringsAsFactors = FALSE
  )
  temas <- temas[!is.na(temas$modulo) & registro_se_lee(programa, temas$year), ]
  if (dbf) {
    temas <- temas[temas$formato == "dbf", ]
  } else {
    grupo <- paste(temas$year, temas$modulo)
    temas <- temas[temas$formato == "csv" | !grupo %in% grupo[temas$formato == "csv"], ]
  }
  temas <- temas[order(temas$year, match(temas$modulo, modulos$modulo), temas$base, method = "radix"), ]
  rownames(temas) <- NULL
  temas
}

# Temas de todos los censos de gobierno con la forma de bases_importinegi().
gobierno_bases <- function() {
  programas <- gobierno_programas()
  tablas <- lapply(programas$programa, function(programa) {
    temas <- gobierno_temas(programa)
    data.frame(
      proyecto = rep(programa, nrow(temas)),
      year = temas$year,
      modulo = temas$modulo,
      base = temas$base,
      descripcion = temas$tema,
      tablas = rep(NA_character_, nrow(temas)),
      cobertura = rep("nacional", nrow(temas)),
      formato = temas$formato,
      tamano_mb = gobierno_megabytes(temas$bytes),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, tablas)
}

# Validacion de los argumentos ---------------------------------------------------

gobierno_validar_year <- function(programa, year) {
  nota <- function(numero) gobierno_nota_year(programa, numero)
  validar_year(year, gobierno_temas(programa)$year, programa, nota = nota)
}

# Aclaracion del error de `year` cuando la edicion pedida es de otro censo. De 2011 a
# 2020, el INEGI levanto uno solo sobre el gobierno, la seguridad publica y el
# sistema penitenciario de las entidades, y despues lo dividio en tres. Tendra su
# propia funcion, cngspspe() (decision del autor, 28-dic): cuando exista, esta nota
# debe remitir a ella.
gobierno_nota_year <- function(programa, year) {
  if (identical(programa, "cnge") && year %in% 2011:2020) {
    return(paste0(
      "De 2011 a 2020, el INEGI levant\u00f3 en su lugar el Censo Nacional de Gobierno, Seguridad P\u00fablica y ",
      "Sistema Penitenciario Estatales (CNGSPSPE), que el paquete todav\u00eda no descarga. "
    ))
  }
  ""
}

# El modulo se acepta con mayusculas, acentos o espacios ("Proteccion civil").
gobierno_validar_modulo <- function(programa, year, modulo) {
  todos <- gobierno_modulos(programa)$modulo
  temas <- gobierno_temas(programa, year)
  propios <- intersect(todos, temas$modulo)
  disponibles <- paste0("M\u00f3dulos de ", programa, "(", year, "): ", enumerar(propios), ".")
  if (is.null(modulo) || length(modulo) != 1 || is.na(modulo)) {
    detener("Falta indicar el m\u00f3dulo en `modulo` (un solo valor). ", disponibles)
  }
  if (!is.character(modulo)) {
    detener("`modulo = ", comillas(modulo), "` no es una opci\u00f3n v\u00e1lida. ", disponibles)
  }
  buscado <- gsub(" ", "_", normalizar_texto(modulo), fixed = TRUE)
  if (!buscado %in% todos) {
    detener("`modulo = ", comillas(modulo), "` no es una opci\u00f3n v\u00e1lida. ", disponibles)
  }
  if (!buscado %in% propios) {
    detener(
      "El m\u00f3dulo \"", buscado, "\" no existe en la edici\u00f3n ", year, ". ", disponibles,
      " Consulta los temas de cada edici\u00f3n con bases_importinegi(\"", programa, "\")."
    )
  }
  buscado
}

# Temas de un modulo como texto para los mensajes: nombre del archivo y titulo.
gobierno_listar_temas <- function(temas) {
  paste0("\n", paste0("  ", temas$base, ": ", temas$tema, collapse = "\n"))
}

# Elige el tema de un modulo. `tema` es una parte del titulo que le da el INEGI
# o del nombre de su archivo, sin distinguir mayusculas ni acentos. Si el texto
# es igual al titulo o al nombre del archivo de un tema, se elige ese tema; si
# no, debe coincidir con un solo tema del modulo.
gobierno_elegir_tema <- function(programa, year, modulo, tema) {
  temas <- gobierno_temas(programa, year)
  temas <- temas[temas$modulo == modulo, ]
  lugar <- paste0("del m\u00f3dulo \"", modulo, "\" de ", year)
  if (is.null(tema)) {
    if (nrow(temas) == 1) {
      return(temas)
    }
    detener(
      "Falta indicar el tema en `tema`: una parte de su t\u00edtulo o del nombre de su archivo. ",
      "Temas ", lugar, " (nombre del archivo y t\u00edtulo):", gobierno_listar_temas(temas)
    )
  }
  if (length(tema) != 1 || is.na(tema) || !is.character(tema) || !nzchar(normalizar_texto(tema))) {
    detener("`tema` debe ser un texto: una parte del t\u00edtulo del tema o del nombre de su archivo.")
  }
  buscado <- normalizar_texto(tema)
  titulo <- normalizar_texto(temas$tema)
  corto <- normalizar_texto(temas$base)
  largo <- normalizar_texto(temas$archivo)

  exactos <- which(titulo == buscado | corto == buscado | largo == buscado)
  if (length(exactos) == 1) {
    return(temas[exactos, ])
  }
  parciales <- if (length(exactos) > 1) {
    exactos
  } else {
    which(grepl(buscado, titulo, fixed = TRUE) | grepl(buscado, corto, fixed = TRUE) |
            grepl(buscado, largo, fixed = TRUE))
  }
  if (length(parciales) == 1) {
    return(temas[parciales, ])
  }
  if (length(parciales) > 1) {
    detener(
      "`tema = ", comillas(tema), "` coincide con ", length(parciales), " temas ", lugar,
      ". Indica uno con m\u00e1s texto o con el nombre de su archivo:",
      gobierno_listar_temas(temas[parciales, ])
    )
  }
  detener(
    "`tema = ", comillas(tema), "` no coincide con ning\u00fan tema ", lugar,
    ". Temas disponibles (nombre del archivo y t\u00edtulo):", gobierno_listar_temas(temas)
  )
}

# `tabla` puede ser NULL (todas), el nombre de una o varias tablas o uno de los
# valores que devuelven la documentacion del tema.
gobierno_especiales <- function() {
  c("indice", "catalogos", "diccionario")
}

gobierno_validar_tabla <- function(tabla, programa = "cngmd") {
  if (is.null(tabla)) {
    return(NULL)
  }
  if (!is.character(tabla) || length(tabla) == 0 || anyNA(tabla) || !all(nzchar(trimws(tabla)))) {
    detener(
      "`tabla` debe ser el nombre de una o varias tablas del tema, o bien ",
      enumerar(gobierno_especiales()), "."
    )
  }
  tabla <- unique(tolower(trimws(tabla)))
  especial <- gsub(" ", "_", normalizar_texto(tabla), fixed = TRUE) %in% gobierno_especiales()
  if (any(especial)) {
    if (length(tabla) > 1) {
      detener(
        "`tabla = ", comillas(tabla[especial][1]), "` se pide sola: devuelve la documentaci\u00f3n ",
        "del tema y no se combina con otras tablas."
      )
    }
    return(normalizar_texto(tabla))
  }
  unique(gobierno_nombre_tabla(tabla, programa))
}

# Claves de las entidades pedidas en `estado`, o NULL para todo el pais.
gobierno_entidades <- function(estado) {
  if (is.null(estado)) {
    return(NULL)
  }
  claves <- estados_claves(estado)
  if ("00" %in% claves) NULL else claves
}

# Contenido del zip de un tema -----------------------------------------------------

# Nombre de una tabla: el del archivo, en minusculas, sin extension y sin las
# siglas del censo con la edicion ("m1s1p3_cngmd2025.csv" pasa a ser "m1s1p3").
gobierno_nombre_tabla <- function(archivo, programa = "cngmd") {
  nombre <- tolower(sub("\\.(csv|dbf)$", "", archivo, ignore.case = TRUE))
  sub(gobierno_dato(programa, "sufijo"), "", nombre)
}

# Clasifica los archivos del zip de un tema. Los zip del INEGI no tienen todos
# la misma forma: la carpeta de las tablas puede estar dentro de otra, llamarse
# "conjunto_de datos" o "Bases_Datos", y 45 zip de datos abiertos usan "\" como
# separador de carpetas. `original` es el nombre con que el zip guarda el
# archivo y `ruta`, el mismo nombre con "/" como separador. Las bitacoras de
# cambios que algunos temas traen en la carpeta de las tablas no son tablas del
# censo ("m2s8p1_cndhf2021_bitacora_de_cambios.csv").
gobierno_contenido <- function(zip, formato, programa = "cngmd") {
  lista <- tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL)
  if (is.null(lista) || nrow(lista) == 0) {
    detener("No se pudo leer el contenido de ", basename(zip), ".")
  }
  original <- lista$Name
  ruta <- gobierno_ruta(original)
  carpeta <- tolower(dirname(ruta))
  archivo <- basename(ruta)
  extension <- tolower(tools::file_ext(archivo))
  en <- function(patron) grepl(paste0("(^|/)", patron, "$"), carpeta)

  catalogo <- en("cat.{1,2}logos") & extension == formato
  diccionario <- en("diccionario[^/]*") & extension == "csv"
  datos <- (en("conjunto_de[_ ]datos") | en("bases?[ _](de[ _])?datos")) & extension == formato
  if (!any(datos)) {
    ajenas <- en("(metadatos|modelo[^/]*|descripcion[^/]*)")
    datos <- extension == formato & !catalogo & !diccionario & !ajenas
  }
  datos <- datos & !grepl("bitacora_de_cambios", tolower(archivo), fixed = TRUE)
  tipo <- rep("otro", length(ruta))
  tipo[diccionario] <- "diccionario"
  tipo[catalogo] <- "catalogo"
  tipo[datos] <- "datos"
  tipo[datos & grepl("^0_indice", tolower(archivo))] <- "indice"
  tipo[grepl("/$", ruta)] <- "carpeta"

  tabla <- gobierno_nombre_tabla(archivo, programa)
  for (clase in c("datos", "catalogo")) {
    tabla[tipo == clase] <- make.unique(tabla[tipo == clase], sep = "_")
  }
  data.frame(original = original, ruta = ruta, tipo = tipo, tabla = tabla, stringsAsFactors = FALSE)
}

# Orden de los nombres de las tablas con los numeros en su orden natural
# ("m1s1p3" antes que "m1s1p12a") y sin depender del idioma del equipo.
gobierno_orden_natural <- function(nombres) {
  clave <- nombres
  numeros <- gregexpr("[0-9]+", clave)
  regmatches(clave, numeros) <- lapply(regmatches(clave, numeros), function(n) {
    formatC(as.numeric(n), width = 8, flag = "0", format = "d")
  })
  order(clave, method = "radix")
}

# Nombre de un archivo dentro de un zip con "/" como separador. Si el nombre no
# es UTF-8 valido (algunos zip guardan sus nombres en la pagina de codigos de
# DOS), cada byte que no es ASCII pasa a ser "_": asi el nombre no depende de
# la configuracion regional del equipo. Este nombre solo sirve para clasificar
# el archivo y nombrar su tabla; para ubicarlo en el zip se usa el original.
gobierno_ruta <- function(nombres) {
  malos <- !validUTF8(nombres)
  nombres[malos] <- vapply(nombres[malos], function(nombre) {
    bytes <- charToRaw(nombre)
    bytes[bytes > as.raw(0x7f)] <- charToRaw("_")
    rawToChar(bytes)
  }, character(1), USE.NAMES = FALSE)
  gsub("\\", "/", nombres, fixed = TRUE)
}

# Nombre de archivo que cualquier sistema acepta: letras, numeros, punto, guion
# y guion bajo.
nombre_seguro <- function(nombres) {
  gsub("[^A-Za-z0-9._-]", "_", nombres, useBytes = TRUE)
}

# Copia una entrada de un zip a `destino`, leyendola por una conexion. No se
# crea ningun archivo con el nombre que trae el zip.
copiar_entrada <- function(zip, entrada, destino) {
  origen <- unz(zip, entrada, open = "rb")
  on.exit(close(origen))
  salida <- file(destino, open = "wb")
  on.exit(close(salida), add = TRUE)
  repeat {
    bloque <- readBin(origen, what = "raw", n = 4 * 1024^2)
    if (length(bloque) == 0) {
      break
    }
    writeBin(bloque, salida)
  }
  invisible(destino)
}

# Extrae del zip los archivos indicados (filas de gobierno_contenido()) y
# devuelve la ruta de cada uno. El nombre que trae el zip solo se usa para
# ubicar el archivo dentro del zip: en disco, cada archivo queda en una carpeta
# numerada y con un nombre en ASCII. Asi no importa que el zip use "\" como
# separador ni que sus nombres no sean UTF-8 valido, que macOS no acepta como
# nombre de archivo.
gobierno_extraer <- function(zip, filas) {
  # Un metodo de compresion que R no abre se dice antes de intentar la copia
  indice <- tryCatch(zip_indice_local(zip), error = function(e) NULL)
  if (!is.null(indice)) {
    zip_exigir_metodos(indice[indice$original %in% filas$original, , drop = FALSE], nombre_inegi(zip))
  }
  carpeta <- tempfile("importinegi_")
  dir.create(carpeta)
  subcarpetas <- file.path(carpeta, sprintf("%04d", seq_len(nrow(filas))))
  archivos <- file.path(subcarpetas, nombre_seguro(basename(filas$ruta)))
  for (i in seq_len(nrow(filas))) {
    dir.create(subcarpetas[i])
    copiado <- tryCatch(
      {
        copiar_entrada(enc2native(zip), filas$original[i], archivos[i])
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
    if (!copiado) {
      unlink(carpeta, recursive = TRUE)
      detener("No se pudo extraer de ", nombre_inegi(zip), ": ", basename(filas$ruta[i]), ".")
    }
  }
  list(carpeta = carpeta, archivos = archivos)
}

# Lectura y preparacion de las tablas -----------------------------------------------

# Claves geograficas de los censos de gobierno, con el ancho que usa el INEGI.
# El nombre de la clave del municipio cambia con la edicion y con la tabla:
# ubic_geo, ubi_geo, ub_geo, ubicageo_c, ubicageo_f o cvegeo.
#
# El censo de derechos humanos estatal tiene 32 informantes, uno por entidad: su
# clave es la primera columna de todas las tablas (`informante`). Se llama
# entidad (2017 a 2019), entidad_a (2020 a 2024, sin ceros a la izquierda) o
# cvegeo (2025), y se deja siempre en 2 digitos, tambien en su catalogo
# (decision del autor, 25-dic). La clave de la entidad de un lugar viene aparte
# desde 2022 (enticve1; cve_ent en 2025) y casi siempre es la misma, pero el
# archivo del organismo de la Ciudad de Mexico esta en el Estado de Mexico: por
# eso `estado` elige las filas por el informante. Las claves de los municipios
# son las del censo federal.
#
# El censo de derechos humanos federal no tiene clave del informante (es uno
# solo, la CNDH), pero algunas de sus tablas desglosan por municipio. De 2020 a
# 2022 traen la clave del municipio en una columna (ubicageo_b, ubicageo_c,
# ubicageo_e), que se deja en 5 digitos. La clave de la entidad viene aparte
# desde 2022 (enticve1) y la del municipio, desde 2023 (municve1); se dejan en
# 2 y en 3 digitos. Las columnas de entidad con catalogo (entidad_c, entfede_c)
# no son claves: se conservan como numero, igual que en su catalogo.
#
# En los modulos de agua potable y de residuos solidos del censo municipal, la
# clave del municipio que informa tiene otros nombres hasta la edicion 2023:
# "folio" o un nombre que empieza asi (folio_pres, folio15075; ediciones de
# 2011 a 2021), un nombre que termina en "_folio" (aps_folio, rsu_folio; 2017)
# y "mnpio" (2023). Solo se reconocen en esos dos modulos: en los demas no hay
# columnas con esos nombres (revisado en las 3,458 tablas del censo). Las
# columnas sdfn_rsur_recib_cve_folio_01 a _15 de 2017 no son la clave y no
# coinciden con el patron. En esos dos modulos, las ediciones de 2013 y de 2015
# traen ademas la clave de 3 digitos del municipio en una columna "municipio"
# (o "municipio1"), que en parte de las tablas de 2013 viene como numero.
gobierno_claves <- function(programa = "cngmd", modulo = NULL) {
  claves <- switch(
    programa,
    cngmd = list(
      municipio = list(patron = "^(ub(ic?a?)?_?geo[a-z_]*|cvegeo)$", ancho = 5),
      entidad = list(patron = "^(cve_ent|cve_entidad|entidad)$", ancho = 2),
      mun = list(patron = "^cve_mun$", ancho = 3)
    ),
    # En el censo de gobiernos estatales informa la administracion publica de cada
    # entidad, y muchas de sus tablas tienen una fila por institucion. La clave de la
    # entidad se llama entidad_a (2021 a 2024, sin ceros a la izquierda), entidad_b
    # (justicia civica de 2021) o cvegeo (2025). Es la primera columna, salvo en las
    # listas de programas y de municipios de medio ambiente, y falta en una sola de las
    # 3,687 tablas: certi_ambi, de 2022, que es un catalogo puesto en el lugar de una
    # tabla. En muchas viene otra vez, con el mismo valor (enticve1, de 2022 a 2024;
    # cve_entidad, en una de 2023; cve_ent, en 2025). La clave del municipio tiene siete
    # nombres: ubicageo_c y ubicageo_e, de 5 digitos, e idmunici, municve1, cve_mun,
    # ag_cve_mpi y re_cve_mpi, de 3. id_mpio no es una clave, sino el numero de la fila
    # (revisado el 28 de diciembre de 2026).
    cnge = list(
      informante = list(patron = "^(entidad_[ab]|cvegeo)$", ancho = 2),
      municipio = list(patron = "^ubicageo_[a-z]+$", ancho = 5),
      entidad = list(patron = "^(enticve[0-9]*|cve_ent|cve_entidad)$", ancho = 2),
      mun = list(patron = "^(municve[0-9]*|idmunici|cve_mun|(ag|re)_cve_mpi)$", ancho = 3)
    ),
    cndhe = list(
      informante = list(patron = "^(entidad|entidad_a|cvegeo)$", ancho = 2),
      municipio = list(patron = "^ubicageo_[a-z]+$", ancho = 5),
      entidad = list(patron = "^(enticve[0-9]*|cve_ent)$", ancho = 2),
      mun = list(patron = "^municve[0-9]*$", ancho = 3)
    ),
    cndhf = list(
      municipio = list(patron = "^ubicageo_[a-z]+$", ancho = 5),
      entidad = list(patron = "^enticve[0-9]*$", ancho = 2),
      mun = list(patron = "^municve[0-9]*$", ancho = 3)
    ),
    # El censo de transparencia estatal tambien tiene un informante por entidad.
    # Su clave es la primera columna de las 1,297 tablas (revisadas el 26 de
    # diciembre de 2026): entidad (hasta 2019) o entidad_a (desde 2020, sin ceros a
    # la izquierda). En 2023 viene otra vez como enticve1, igual en todas las filas,
    # y cuatro tablas traen la del municipio (municve1). cvegeo y cve_ent son los
    # nombres que el INEGI les da desde 2025 en el de derechos humanos.
    cntaippdpe = list(
      informante = list(patron = "^(entidad|entidad_a|cvegeo)$", ancho = 2),
      entidad = list(patron = "^(enticve[0-9]*|cve_ent)$", ancho = 2),
      mun = list(patron = "^municve[0-9]*$", ancho = 3)
    ),
    # El censo de transparencia federal tampoco tiene clave del informante (es
    # uno solo, el INAI). Solo la edicion 2023 trae claves: la de la entidad y
    # la del municipio donde estan el Instituto y sus archivos (enticve1,
    # municve1), en 2 y en 3 digitos.
    cntaippdpf = list(
      entidad = list(patron = "^enticve[0-9]*$", ancho = 2),
      mun = list(patron = "^municve[0-9]*$", ancho = 3)
    ),
    detener("No se reconoce el censo de gobierno \"", programa, "\".")
  )
  if (identical(programa, "cngmd") && !is.null(modulo) && modulo %in% c("agua", "residuos")) {
    claves$municipio$patron <- "^(ub(ic?a?)?_?geo[a-z_]*|cvegeo|folio[a-z0-9_]*|[a-z0-9_]+_folio|mnpio)$"
    claves$mun$patron <- "^(cve_mun|municipio[0-9]*)$"
  }
  claves
}

# Tamano de un archivo en megabytes, con un decimal. Un archivo de menos de
# 50 KB no se redondea a cero: se da con dos decimales (el tema mas pequeno
# del censo de transparencia federal pesa 44.7 KB, 0.04 MB).
gobierno_megabytes <- function(bytes) {
  megabytes <- round(bytes) / 1024^2
  tamano <- round(megabytes, 1)
  chicos <- !is.na(tamano) & tamano == 0 & megabytes > 0
  tamano[chicos] <- round(megabytes[chicos], 2)
  tamano
}

# Columnas que se devuelven siempre como texto, tal como las publica el INEGI
# y sin completarlas con ceros (decisiones del autor, 27-nov, 25-dic y 28-dic).
#
# Los telefonos y sus extensiones, en los seis censos: son la columna telefo1 (y
# extenci1) y, en los residuos de 2019 del municipal, las que terminan en _tel y en
# _lada. Un telefono no es una cantidad, y sin esta regla era numero en 26 tablas y
# texto en las demas, que traen siglas, extensiones o dos telefonos (revisado el 28 de
# diciembre de 2026 en las 14,278 tablas en CSV de los seis censos). No son telefonos
# las columnas sistelef_d ni las que terminan en num_telefonico, que son cantidades.
#
# Las coordenadas, en todos los censos menos los dos de la version 2.0.0: la longitud
# puede traer un cero a la izquierda ("-099.186492"), la edicion 2020 de los de
# transparencia escribe los decimales con dos puntos y la edicion 2018 del de
# derechos humanos estatal (latitud, longitud) mezcla decimales con grados, minutos
# y segundos. Y, en el registro de datos estadisticos de transparencia de 2023, los
# identificadores con que se unen sus tablas. Sin esta regla, el tipo de una columna
# dependeria de los valores de cada tabla: el folio de las solicitudes seria numero
# en una tabla y texto en otra.
gobierno_texto <- function(programa = "cngmd", modulo = NULL) {
  telefonos <- "^(telefo|extenci)[0-9]*$|^[a-z]+_(tel|lada)$"
  if (programa %in% c("cngmd", "cndhf")) {
    return(telefonos)
  }
  patrones <- c("^(latitud|longitud?)[0-9]*$", telefonos)
  if (identical(programa, "cntaippdpf") && identical(modulo, "registro")) {
    patrones <- c(
      patrones,
      "^(id_sujeto_obligado|ramo|unidad_responsable|folio_solicitud|folio_solicitud_impugnada)$"
    )
  }
  patrones
}

# Columnas de una tabla que son claves geograficas, por tipo.
gobierno_columnas_clave <- function(datos, programa = "cngmd", modulo = NULL) {
  lapply(gobierno_claves(programa, modulo), function(clave) {
    names(datos)[grepl(clave$patron, tolower(names(datos)))]
  })
}

# Completa con ceros a la izquierda los valores que son numeros ("1001" o 1001
# pasan a ser "01001"); los demas valores no cambian.
gobierno_rellenar <- function(valores, ancho) {
  texto <- if (is.numeric(valores)) {
    as.character(as.integer(round(valores)))
  } else {
    trimws(as.character(valores))
  }
  cortos <- !is.na(texto) & grepl("^[0-9]+$", texto) & nchar(texto) < ancho
  texto[cortos] <- paste0(strrep("0", ancho - nchar(texto[cortos])), texto[cortos])
  texto
}

# Deja en 3 digitos la clave de un municipio que viene escrita junto con la de su
# entidad: "5001", en la entidad "05", pasa a ser "001". Asi publica el INEGI
# 1,015 filas de nueve entidades en la tabla m2s9p3 del censo de derechos humanos
# estatal de 2023; en las demas filas y tablas, la clave ya tiene 3 digitos
# (revisado el 25 de diciembre de 2026 en las 1,704 tablas del censo).
gobierno_solo_municipio <- function(municipio, entidad) {
  completa <- gobierno_rellenar(municipio, 5)
  junta <- which(grepl("^[0-9]{4,5}$", municipio) & substr(completa, 1, 2) == entidad)
  municipio[junta] <- substr(completa[junta], 3, 5)
  municipio
}

# Marcas que significan "no aplica" y celdas sin dato: la sigla "NA", "N/A" y
# "NO APLICA" (estas dos, escritas con mayusculas o con minusculas), y las
# celdas que solo tienen espacios, pasan a ser NA. Las demas siglas y marcas
# ("NSS", "ND", "NS", "NO SE SABE") se conservan: dicen por que falta el dato.
#
# "No aplicable" entro en la regla general de las marcas el 20 de diciembre de
# 2026, para la version 2.1.0. Aqui la convierten los censos de esa version. Los dos
# de la 2.0.0, cngmd() y cndhf(), no cambian: no se ha comprobado si sus tablas la
# traen.
#
# En un catalogo, "No aplica" no es un dato que falta, sino el significado de un
# codigo (el 0, en casi todos): se conserva, y solo las celdas sin texto pasan a
# ser NA. Lo traen 2,952 de los 7,442 catalogos en CSV de cngmd(), cndhf() y
# cntaippdpf() (leidos el 24 de diciembre de 2026), 490 de los 1,495 de cndhe() (el
# 25), 544 de los 1,580 de cntaippdpe() (el 26) y 1,526 de los 3,354 de cnge() (el 28).
gobierno_no_aplica <- function(datos, programa = "cngmd", catalogo = FALSE) {
  siglas <- c("", "NA")
  palabras <- c("N/A", "NO APLICA", if (!programa %in% c("cngmd", "cndhf")) "NO APLICABLE")
  if (catalogo) {
    siglas <- ""
    palabras <- character()
  }
  for (columna in names(datos)) {
    valores <- datos[[columna]]
    if (!is.character(valores)) {
      next
    }
    unicos <- unique(valores)
    unicos <- unicos[!is.na(unicos)]
    limpios <- trimws(unicos)
    marcas <- unicos[limpios %in% siglas | toupper(limpios) %in% palabras]
    if (length(marcas) > 0) {
      valores[valores %in% marcas] <- NA_character_
      datos[[columna]] <- valores
    }
  }
  datos
}

# Tablas que escriben los decimales con coma ("20,69639"): siete del modulo de
# residuos solidos del censo municipal de 2019. En las demas ediciones y
# modulos ninguna columna los trae asi (revisado en todas las tablas).
gobierno_tablas_coma <- function() {
  c(
    "cngmd/2019/disp_final_rsu_cngmd2019/secc_iii_td_m6_2019_sdfn_rsur",
    "cngmd/2019/est_gen_comp_rsu_cngmd2019/secc_iv_tr_m6_2019",
    "cngmd/2019/rec_rsu_cngmd2019/secc_i_td_m6_2019_admn_rsur",
    "cngmd/2019/rec_rsu_cngmd2019/secc_i_td_m6_2019_esta_trns",
    "cngmd/2019/rec_rsu_cngmd2019/secc_i_td_m6_2019_vehi_tipo",
    "cngmd/2019/rec_rsu_cngmd2019/secc_i_tr_m6_2019",
    "cngmd/2019/trat_rsu_cngmd2019/secc_ii_td_m6_2019_trat_rsur"
  )
}

# Cambia la coma decimal por punto en las columnas de texto cuyos valores son
# todos numeros, enteros o con coma decimal, para que se conviertan a numero.
# Una columna con cualquier otro valor (un numero interior "29,800" entre
# textos, por ejemplo) no cambia.
gobierno_coma_decimal <- function(datos, excepto = NULL) {
  for (columna in setdiff(names(datos), excepto)) {
    valores <- datos[[columna]]
    if (!is.character(valores)) {
      next
    }
    presentes <- trimws(valores[!is.na(valores)])
    if (length(presentes) > 0 && any(grepl(",", presentes, fixed = TRUE)) &&
        all(grepl("^-?[0-9]+(,[0-9]+)?$", presentes))) {
      datos[[columna]] <- sub(",", ".", valores, fixed = TRUE)
    }
  }
  datos
}

# Prepara una tabla recien leida: las marcas de "no aplica" y las celdas de
# solo espacios pasan a ser NA (ver gobierno_no_aplica()); las claves
# geograficas quedan como texto con ceros a la izquierda, y las columnas que
# solo contienen numeros se convierten a numero. Los nombres de las columnas
# se pasan a mayusculas despues, en gobierno_leer_tabla(). Las siglas "NSS", "ND" y "NS" se conservan, asi que las columnas que
# las contienen quedan como texto. El texto "NULL" ya llega convertido en NA
# desde la lectura (ver nulos_a_na()). `coma` indica que la tabla escribe los
# decimales con coma, y `catalogo`, que es un catalogo y no una tabla de datos.
gobierno_preparar <- function(datos, programa = "cngmd", modulo = NULL, coma = FALSE, catalogo = FALSE) {
  datos <- gobierno_no_aplica(datos, programa, catalogo)
  columnas <- gobierno_columnas_clave(datos, programa, modulo)
  claves <- gobierno_claves(programa, modulo)
  for (tipo in names(columnas)) {
    for (columna in columnas[[tipo]]) {
      datos[[columna]] <- gobierno_rellenar(datos[[columna]], claves[[tipo]]$ancho)
    }
  }
  if (identical(programa, "cndhe") && length(columnas$entidad) > 0) {
    for (columna in columnas$mun) {
      datos[[columna]] <- gobierno_solo_municipio(datos[[columna]], datos[[columnas$entidad[1]]])
    }
  }
  protegidas <- unlist(columnas, use.names = FALSE)
  for (patron in gobierno_texto(programa, modulo)) {
    protegidas <- c(protegidas, names(datos)[grepl(patron, tolower(names(datos)))])
  }
  if (coma) {
    datos <- gobierno_coma_decimal(datos, excepto = protegidas)
  }
  convertir_numericas(datos, texto = protegidas)
}

# Lee un CSV. Si R advierte algo al leerlo y el archivo termina dentro de un
# texto entre comillas, el archivo esta cortado a la mitad de un registro (asi
# publica el INEGI la tabla fallpoed del censo municipal de 2019): la
# advertencia de R, en ingles, se sustituye por una en espanol que nombra la
# tabla. La fila incompleta se conserva. Cualquier otra advertencia pasa igual.
#
# Una tabla del censo de gobiernos estatales de 2023 (prootros) viene separada con
# tabuladores. Leida con comas queda en una sola columna, con los tabuladores dentro
# de su nombre, y entonces se lee otra vez con su separador.
gobierno_leer_csv <- function(archivo, tabla = NULL) {
  avisos <- list()
  leer <- function(separador) {
    withCallingHandlers(
      leer_csv(archivo, separador),
      warning = function(aviso) {
        avisos[[length(avisos) + 1]] <<- aviso
        invokeRestart("muffleWarning")
      }
    )
  }
  datos <- leer(",")
  if (length(datos) == 1 && grepl("\t", names(datos), fixed = TRUE)) {
    avisos <- list()
    datos <- leer("\t")
  }
  if (length(avisos) > 0) {
    if (comillas_sin_cerrar(archivo)) {
      warning(
        "El archivo de la tabla ", if (is.null(tabla)) "" else paste0("\"", tabla, "\" "),
        "termina con un registro incompleto: as\u00ed lo publica el INEGI. ",
        "La \u00faltima fila de la tabla puede tener datos incompletos.",
        call. = FALSE
      )
    } else {
      for (aviso in avisos) {
        warning(aviso)
      }
    }
  }
  datos
}

# TRUE si el archivo tiene un numero impar de comillas dobles, es decir, si
# termina dentro de un texto entre comillas.
comillas_sin_cerrar <- function(archivo) {
  conexion <- file(archivo, open = "rb")
  on.exit(close(conexion))
  total <- 0
  repeat {
    bloque <- readBin(conexion, "raw", n = 1048576L)
    if (length(bloque) == 0) {
      break
    }
    total <- total + sum(bloque == as.raw(34L))
  }
  total %% 2 == 1
}

# Lee una tabla sin prepararla. El formato se indica en lugar de deducirlo del
# nombre del archivo: algunos zip guardan sus carpetas con nombres que no son
# texto valido en UTF-8. `acentos` indica que el texto trae letras con acento
# danadas de varias maneras en una misma columna, y hay que repararlas palabra
# por palabra (ver reparar_acentos()).
gobierno_leer_cruda <- function(archivo, formato, tabla = NULL, acentos = FALSE) {
  if (identical(formato, "dbf")) {
    reparado <- gobierno_reparar_dbf(archivo)
    if (!identical(reparado, archivo)) {
      on.exit(unlink(reparado), add = TRUE)
    }
    leer_dbf(reparado, mezclado = acentos)
  } else {
    gobierno_leer_csv(archivo, tabla)
  }
}

# Lee una tabla y la prepara (ver gobierno_leer_cruda() y gobierno_preparar()).
#
# Los nombres de las columnas se devuelven en mayusculas, como en todas las
# funciones de descarga del paquete. El INEGI publica en minusculas casi todas
# las columnas de los dos censos (51,950 de 52,820 en los 683 temas; barrido
# del 4 de diciembre de 2026); las que vienen en mayusculas son de los temas
# de 2011 a 2015 del censo municipal. Ninguna tabla tiene dos columnas que
# solo se distingan por las mayusculas. Vale para las tablas y para los
# catalogos, que se leen con esta funcion.
gobierno_leer_tabla <- function(archivo, formato, programa = "cngmd", modulo = NULL, tabla = NULL,
                                coma = FALSE, acentos = FALSE, catalogo = FALSE) {
  datos <- gobierno_leer_cruda(archivo, formato, tabla, acentos = acentos)
  nombres_mayusculas(gobierno_preparar(datos, programa, modulo, coma = coma, catalogo = catalogo))
}

# Algunos DBF del censo municipal de 2011 declaran en su encabezado mas
# registros de los que contienen (50,122 en lugar de unos 2,450); al leerlos
# tal cual, las filas que faltan llegan vacias. Si el archivo es mas corto de lo
# que declara, devuelve la ruta de una copia con el numero real de registros;
# si no, la misma ruta.
gobierno_reparar_dbf <- function(archivo) {
  encabezado <- readBin(archivo, "raw", n = 12)
  if (length(encabezado) < 12) {
    return(archivo)
  }
  entero <- function(bytes) sum(as.numeric(bytes) * 256^(seq_along(bytes) - 1))
  declarados <- entero(encabezado[5:8])
  largo_encabezado <- entero(encabezado[9:10])
  largo_registro <- entero(encabezado[11:12])
  if (largo_registro == 0) {
    return(archivo)
  }
  reales <- floor((file.size(archivo) - largo_encabezado) / largo_registro)
  if (reales < 0 || reales >= declarados) {
    return(archivo)
  }
  copia <- tempfile("importinegi_", fileext = ".dbf")
  file.copy(archivo, copia)
  conexion <- file(copia, open = "r+b")
  on.exit(close(conexion))
  seek(conexion, where = 4, rw = "write")
  writeBin(as.integer(reales), conexion, size = 4, endian = "little")
  copia
}

# Clave de la entidad de cada fila: la del informante o, si el censo no la tiene,
# los dos primeros digitos de la clave del municipio o la clave de la entidad.
# NULL si la tabla no tiene ninguna.
gobierno_entidad_fila <- function(datos, programa = "cngmd", modulo = NULL) {
  columnas <- gobierno_columnas_clave(datos, programa, modulo)
  if (length(columnas$informante) > 0) {
    return(datos[[columnas$informante[1]]])
  }
  if (length(columnas$municipio) > 0) {
    return(substr(datos[[columnas$municipio[1]]], 1, 2))
  }
  if (length(columnas$entidad) > 0) {
    return(datos[[columnas$entidad[1]]])
  }
  NULL
}

# Conserva las filas de las entidades pedidas. Devuelve NULL si la tabla no
# tiene clave geografica.
gobierno_filtrar_entidades <- function(datos, entidades, programa = "cngmd", modulo = NULL) {
  entidad <- gobierno_entidad_fila(datos, programa, modulo)
  if (is.null(entidad)) {
    return(NULL)
  }
  datos <- datos[!is.na(entidad) & entidad %in% entidades, , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

# Indice de las tablas de un tema: el nombre de cada tabla y su contenido. El
# INEGI incluye el indice en los zip desde la edicion 2021 del censo municipal y
# la 2020 de los demas; en las anteriores, el contenido sale del diccionario de
# datos (ver gobierno_indice_diccionario()). Sus columnas se llaman TABLA y
# CONTENIDO, en mayusculas como las de las tablas; los nombres de las tablas van
# en minusculas, como se piden en `tabla`.
gobierno_indice <- function(tablas, archivo = NA_character_, programa = "cngmd") {
  indice <- data.frame(TABLA = tablas, CONTENIDO = rep(NA_character_, length(tablas)),
                       stringsAsFactors = FALSE)
  if (is.na(archivo)) {
    return(indice)
  }
  crudo <- tryCatch(leer_csv(archivo), error = function(e) NULL)
  nombres <- tolower(names(crudo))
  if (is.null(crudo) || !all(c("archivo", "contenido") %in% nombres)) {
    return(indice)
  }
  descritas <- gobierno_nombre_tabla(crudo[[match("archivo", nombres)]], programa)
  indice$CONTENIDO <- crudo[[match("contenido", nombres)]][match(indice$TABLA, descritas)]
  indice
}

# Indice de un tema de las ediciones que no lo traen, con lo que dice su
# diccionario de datos, que viene en el mismo zip (decision del autor, 26-dic). Una
# tabla que el diccionario no describe queda con NA. En los 548 temas de esas
# ediciones, el diccionario describe 2,907 de las 2,983 tablas (revisado el 26 de
# diciembre de 2026).
gobierno_indice_diccionario <- function(tablas, archivos, programa, year) {
  descripciones <- gobierno_descripciones(archivos, programa)
  nombres <- tablas
  otros <- gobierno_otro_nombre(programa, year)
  cambian <- tablas %in% names(otros)
  nombres[cambian] <- otros[tablas[cambian]]
  data.frame(TABLA = tablas, CONTENIDO = descripciones$texto[match(nombres, descripciones$tabla)],
             stringsAsFactors = FALSE)
}

# Descripcion de cada tabla en un diccionario de datos con forma de reporte, como
# los publica el INEGI hasta 2019. Lo que se dice de cada tabla empieza con una
# celda como estas; la segunda es de los modulos de agua y de residuos del censo
# municipal de 2019:
#
#   Archivo: PERSO_OG.dbf (Contiene variables que caracterizan a ...)
#   Tabla: secc_iii_td_m6_2019_orgn_rsur (Origen de los residuos)
#
# Las columnas que el diccionario lista despues de esa celda son las de la tabla
# que nombra, tambien cuando la nombra dos veces (la descripcion es la misma). Se
# lee por celdas y no por filas, porque el reporte no tiene la forma de una tabla.
# Algunos no estan en UTF-8: la codificacion se decide con todas las celdas del
# documento, como en las tablas (ver texto_ordenar()).
gobierno_descripciones <- function(archivos, programa = "cngmd") {
  celdas <- lapply(archivos, function(archivo) {
    texto_ordenar(tryCatch(
      suppressWarnings(scan(archivo, what = "", sep = ",", quote = "\"", encoding = "UTF-8", quiet = TRUE)),
      error = function(e) character()
    ))
  })
  celdas <- trimws(gsub("[[:space:]]+", " ", as.character(unlist(celdas))))
  inicio <- "^(archivos?|tabla) ?:? ([a-z0-9_-]+) ?([.] ?(dbf|csv))? ?[(]"
  celdas <- celdas[grepl(inicio, celdas, ignore.case = TRUE)]
  tabla <- gobierno_nombre_tabla(sub(paste0(inicio, ".*$"), "\\2", celdas, ignore.case = TRUE), programa)
  texto <- sub(inicio, "", celdas, ignore.case = TRUE)
  # El ultimo parentesis cierra la descripcion, salvo que sea de una aclaracion
  # ("(mayo - julio 2017)")
  cuantos <- function(signo) nchar(gsub(paste0("[^", signo, "]"), "", texto))
  sobra <- cuantos(")") > cuantos("(")
  texto[sobra] <- sub(" ?[)][ .]*$", "", texto[sobra])
  data.frame(tabla = tabla, texto = texto, stringsAsFactors = FALSE)
}

# Tablas que el diccionario de datos nombra de otra forma. Las que terminan en
# numero son partes de una misma tabla, que el INEGI dividio porque tiene muchas
# filas. En todas, las columnas que describe el diccionario son las de la tabla.
gobierno_otro_nombre <- function(programa, year) {
  partes <- function(prefijo, cuantas, nombre) {
    stats::setNames(rep(nombre, cuantas), paste0(prefijo, seq_len(cuantas)))
  }
  justicia <- c("cargedad", "cargingr", "per_esco", "rechuman", "capcelda", "inframun", "supercel", "tipoceld")
  switch(
    paste(programa, year),
    "cngmd 2011" = c(queja_ir = "queja_r"),
    "cngmd 2013" = partes("ejer_fn", 2, "ejer_fnc"),
    "cngmd 2015" = c(
      re_pres = "rec_pres", partes("ejer_fn", 6, "ejer_fnc"), partes("fen_pert_", 3, "fen_pert"),
      partes("spre_hu", 6, "spre_hum")
    ),
    "cngmd 2019" = stats::setNames(justicia, paste0(justicia, "_da1")),
    "cnge 2024" = c(munclima = "muclima"),
    "cntaippdpe 2016" = c(medaprem = "med_apre"),
    character()
  )
}

# Tabla a la que corresponde un archivo del diccionario de datos: el nombre de
# la tabla forma parte del nombre del archivo.
gobierno_tabla_diccionario <- function(archivo, tablas, programa = "cngmd", year = NULL) {
  nombre <- sub("^(diccionario(_de)?_datos|dd|fd)_", "", gobierno_nombre_tabla(archivo, programa))
  if (nombre %in% tablas) {
    return(nombre)
  }
  otros <- gobierno_otro_nombre(programa, year)
  if (nombre %in% otros) {
    return(names(otros)[match(nombre, otros)])
  }
  contenidas <- tablas[vapply(tablas, function(tabla) {
    grepl(paste0("(^|[^a-z0-9])", tabla, "($|[^a-z0-9])"), nombre)
  }, logical(1))]
  if (length(contenidas) == 0) nombre else contenidas[which.max(nchar(contenidas))]
}

# Diccionario de datos de un tema en una sola tabla. Desde la edicion 2021 el
# INEGI publica un CSV por tabla, con una fila por variable; antes, el
# diccionario era un documento. La columna COLUMNA, con el nombre de cada
# variable, se devuelve en mayusculas, para que coincida con los nombres de
# las columnas de las tablas.
gobierno_diccionario <- function(archivos, tablas, programa = "cngmd", year = NULL) {
  partes <- lapply(archivos, function(archivo) {
    crudo <- tryCatch(leer_csv(archivo), error = function(e) NULL)
    if (is.null(crudo) || nrow(crudo) == 0) {
      return(NULL)
    }
    # Los encabezados cambian entre temas (con o sin acentos, con "_" o con
    # espacios): se dejan en mayusculas, sin acentos ni espacios.
    # En algunos archivos de 2025 los acentos del encabezado llegan mal
    # codificados; esas columnas se reconocen por el resto de su nombre.
    nombres <- toupper(gsub(" ", "_", normalizar_texto(names(crudo)), fixed = TRUE))
    nombres[grepl("^DESCRIP", nombres)] <- "DESCRIPCION"
    nombres[grepl("^C.*DIGO.*V.*LIDO$", nombres)] <- "CODIGO_VALIDO"
    names(crudo) <- nombres
    if (!all(c("COLUMNA", "DESCRIPCION") %in% names(crudo))) {
      return(NULL)
    }
    crudo$COLUMNA <- toupper(crudo$COLUMNA)
    data.frame(TABLA = gobierno_tabla_diccionario(basename(gobierno_ruta(archivo)), tablas, programa, year), crudo,
               stringsAsFactors = FALSE, check.names = FALSE)
  })
  partes <- partes[!vapply(partes, is.null, logical(1))]
  if (length(partes) == 0) {
    return(NULL)
  }
  columnas <- unique(unlist(lapply(partes, names)))
  partes <- lapply(partes, function(parte) {
    for (columna in setdiff(columnas, names(parte))) {
      parte[[columna]] <- NA_character_
    }
    parte[, columnas, drop = FALSE]
  })
  diccionario <- do.call(rbind, partes)
  rownames(diccionario) <- NULL
  diccionario
}

# Tablas que reunen varias preguntas -------------------------------------------------------
#
# En unas pocas ediciones, el INEGI puso en una misma tabla varias preguntas del
# cuestionario, una debajo de otra, y la columna estructu dice a cual pertenece cada
# fila. Los totales se repiten: en la tabla rec_hum del censo de transparencia estatal
# de 2016 hay 1,435 personas, y la suma de la columna completa da 10,045, porque
# estan siete veces, por sexo y en seis cruces mas. La funcion devuelve la tabla
# como la publica el INEGI y lo avisa (decision del autor, 26-dic).
#
# Tablas con mas de una pregunta: 25 de 49 en el censo municipal de 2013 y 66 de 91
# en el de 2015; 64 de 77 en el de transparencia estatal de 2016 y 63 de 76 en el
# federal del mismo año. Las demas ediciones no traen esa columna (revisado el 26
# de diciembre de 2026). En la de 2011 del censo municipal, unas 16 de 55 tablas
# tambien juntan preguntas, sin una columna que las distinga: lo dice la ayuda.

# TRUE si la tabla, ya preparada, trae filas de mas de una pregunta.
gobierno_varias_preguntas <- function(datos) {
  preguntas <- unique(datos[["ESTRUCTU"]])
  sum(!is.na(preguntas)) > 1
}

# Aviso de las tablas que se devuelven con varias preguntas. `catalogos` son los
# del tema: el que describe la columna se llama "estructu" ("estruct" en un tema de
# 2015) y falta en uno de los 102 temas que la traen.
gobierno_avisar_preguntas <- function(tablas, year, catalogos) {
  if (length(tablas) == 0) {
    return(invisible())
  }
  catalogo <- catalogos[grepl("^estructu?$", catalogos)]
  message(
    "En la edici\u00f3n ", year, ", el INEGI re\u00fane varias preguntas del cuestionario en una sola tabla, ",
    "y los totales pueden repetirse. Es el caso de ", enumerar_y(tablas), ". La columna ESTRUCTU dice a ",
    "qu\u00e9 pregunta pertenece cada fila",
    if (length(catalogo) > 0) paste0(", y el cat\u00e1logo ", comillas(catalogo[1]), " la describe"),
    ". Elige una pregunta antes de sumar."
  )
}

# Listas de municipios publicadas por partes ---------------------------------------------
#
# En 2020 y 2021, los dos censos de derechos humanos publican sus listas de
# municipios en varias tablas. La principal trae los totales completos, pero
# solo una parte de los municipios (hasta 25 por entidad en el censo estatal y 25
# de todo el pais en el federal): suma los demas en la fila "Resto de los
# municipios" (clave 998). Otra tabla desglosa esa fila, municipio por
# municipio. Las funciones unen las dos y sustituyen la fila por su desglose
# (decision del autor, 25-dic): desde 2022, el INEGI publica cada lista asi, en
# una sola tabla.
#
# Comprobado ese dia con los archivos del INEGI, en las once listas que se unen:
# la fila "Resto" es la suma de su desglose en todas las celdas que se pueden
# comparar, ningun municipio esta en las dos tablas y la suma de cada tabla unida
# es la de la principal.
#
# El censo federal de 2020 tambien trae tres listas en dos tablas (m2p7, m2p91 y
# m2p92), pero la segunda no tiene datos por municipio, y en dos de ellas asigna
# las cantidades de la fila "Resto" a una clave de Oaxaca ("20997", municipio no
# especificado). No se unen ni se avisa (decision del autor, 25-dic).

# Listas que se unen en una edicion: el nombre de la tabla unida, la tabla
# principal (o varias, si el INEGI repartio entre ellas las columnas), la que
# desglosa la fila "Resto" y la que describe en el indice la lista completa.
gobierno_listas <- function(programa, year) {
  lista <- function(nombre, principales = nombre, desglose = paste0(nombre, "a"), descrita = nombre) {
    list(nombre = nombre, principales = principales, desglose = desglose, descrita = descrita,
         partes = c(principales, desglose))
  }
  edicion <- paste(programa, year)
  if (identical(edicion, "cndhe 2020")) {
    return(list(lista("m2p7"), lista("m2p91"), lista("m2p92")))
  }
  if (edicion %in% c("cndhe 2021", "cndhf 2021")) {
    return(list(
      lista("m2s1p7"),
      lista("m2s9p1"),
      # Las tablas "a", "b" y "c" reparten las columnas por ambito de gobierno
      # (federal, estatal y municipal) y la "d" las trae todas, en el mismo orden y
      # con otros nombres. Quedan los nombres de las tres primeras, que son los que
      # usa el INEGI en 2022.
      lista("m2s9p2", principales = c("m2s9p2a", "m2s9p2b", "m2s9p2c"), desglose = "m2s9p2d", descrita = "m2s9p2d"),
      lista("m2s9p3")
    ))
  }
  list()
}

# Informante, clave del municipio y codigo de esa clave en cada fila de una lista
# de municipios. En el censo federal hay un solo informante. NULL si la tabla no
# tiene una columna con la clave del municipio.
gobierno_lista_filas <- function(datos, programa) {
  columnas <- gobierno_columnas_clave(datos, programa)
  if (length(columnas$municipio) != 1) {
    return(NULL)
  }
  municipio <- gobierno_rellenar(datos[[columnas$municipio]], 5)
  informante <- rep("", nrow(datos))
  if (length(columnas$informante) > 0) {
    informante <- gobierno_rellenar(datos[[columnas$informante[1]]], 2)
  }
  data.frame(informante = informante, clave = paste(informante, municipio), codigo = substr(municipio, 3, 5),
             stringsAsFactors = FALSE)
}

# Une las tablas de una lista de municipios, leidas sin preparar: la clase de cada
# columna se decide despues, con todas las filas. Devuelve NULL si las tablas no
# tienen la forma esperada, y entonces se devuelven como las publica el INEGI: si
# corrige sus archivos, unirlas podria repetir municipios.
gobierno_unir_lista <- function(principales, desglose, programa) {
  filas <- lapply(principales, gobierno_lista_filas, programa = programa)
  detalle <- gobierno_lista_filas(desglose, programa)
  if (is.null(detalle) || any(vapply(filas, is.null, logical(1)))) {
    return(NULL)
  }
  # Las columnas repartidas entre varias tablas principales, una junto a otra
  unida <- principales[[1]]
  for (i in seq_along(principales)[-1]) {
    if (!identical(filas[[i]]$clave, filas[[1]]$clave)) {
      return(NULL)
    }
    propias <- setdiff(names(principales[[i]]), names(unida))
    unida[propias] <- principales[[i]][propias]
  }
  filas <- filas[[1]]
  # El desglose trae las mismas columnas; si estaban repartidas, con otros nombres
  comunes <- names(desglose) %in% names(unida)
  if (ncol(desglose) != ncol(unida) || !identical(names(desglose)[comunes], names(unida)[comunes]) ||
      (length(principales) == 1 && !all(comunes))) {
    return(NULL)
  }
  names(desglose) <- names(unida)

  # La fila "Resto" (998) sale si su desglose esta: en la principal debe haber una
  # por cada informante con desglose, y ninguno de los municipios desglosados
  municipales <- !detalle$codigo %in% c("997", "998", "999", NA)
  con_desglose <- unique(detalle$informante[municipales])
  resto <- filas$codigo %in% "998" & filas$informante %in% con_desglose
  if (length(con_desglose) == 0 || !all(con_desglose %in% filas$informante[resto]) ||
      any(detalle$clave[municipales] %in% filas$clave)) {
    return(NULL)
  }
  unida <- unida[!resto, , drop = FALSE]
  filas <- filas[!resto, ]
  resto <- detalle$codigo %in% "998" & detalle$informante %in% con_desglose
  desglose <- desglose[!resto, , drop = FALSE]
  detalle <- detalle[!resto, ]

  # Las claves de "no especificado" (997) y "no identificado" (999) pueden estar en
  # las dos tablas: queda la fila de la principal, salvo que solo la otra tenga datos
  columnas <- unlist(gobierno_columnas_clave(unida, programa), use.names = FALSE)
  columnas <- setdiff(names(unida)[!grepl("^municip[0-9]*$", names(unida))], columnas)
  con_datos <- function(datos) rowSums(!is.na(gobierno_no_aplica(datos[columnas], programa))) > 0
  lugar <- match(detalle$clave, filas$clave)
  mejores <- !is.na(lugar) & con_datos(desglose) & !con_datos(unida)[lugar]
  quedan <- setdiff(seq_len(nrow(unida)), lugar[mejores])
  entran <- is.na(lugar) | mejores
  unida <- rbind(unida[quedan, , drop = FALSE], desglose[entran, , drop = FALSE])
  unida <- unida[order(c(filas$clave[quedan], detalle$clave[entran]), method = "radix"), , drop = FALSE]
  rownames(unida) <- NULL
  unida
}

# Listas de un tema que se pueden unir, con su tabla unida en `datos`. `tablas` son
# las del zip del tema y `leer` lee una por su nombre, sin prepararla.
gobierno_unir_listas <- function(programa, year, tablas, leer) {
  unidas <- list()
  for (lista in gobierno_listas(programa, year)) {
    if (!all(lista$partes %in% tablas) || lista$nombre %in% setdiff(tablas, lista$partes)) {
      next
    }
    lista$datos <- gobierno_unir_lista(lapply(lista$principales, leer), leer(lista$desglose), programa)
    if (!is.null(lista$datos)) {
      unidas[[lista$nombre]] <- lista
    }
  }
  unidas
}

# Aviso de las listas que la funcion une. Cuando devuelve las tablas como las
# publica el INEGI no hay aviso (decision del autor, 25-dic).
gobierno_avisar_listas <- function(programa, unidas) {
  if (length(unidas) == 0) {
    return(invisible())
  }
  partes <- vapply(unidas, function(lista) {
    paste0(enumerar_y(lista$partes), ", en ", comillas(lista$nombre))
  }, character(1))
  message(
    "El INEGI publica ", if (length(unidas) == 1) "una" else "cada",
    " lista de municipios de este tema en varias tablas, y ", programa, "() las une: ",
    paste(partes, collapse = "; "),
    ". La fila \"Resto de los municipios\" se sustituye por los municipios que suma."
  )
}

# Nombres de las tablas de un tema, con cada tabla unida en lugar de sus partes.
gobierno_nombres_unidos <- function(tablas, unidas) {
  partes <- unlist(lapply(unidas, function(lista) lista$partes), use.names = FALSE)
  tablas <- c(setdiff(tablas, partes), names(unidas))
  tablas[gobierno_orden_natural(tablas)]
}

# Indice y diccionario de un tema, con cada tabla unida en lugar de sus partes. Las
# columnas de la que desglosa la fila "Resto" son las mismas de la principal.
gobierno_indice_unido <- function(indice, unidas) {
  for (lista in unidas) {
    fila <- match(lista$descrita, indice$TABLA)
    indice$TABLA[fila] <- lista$nombre
    indice <- indice[!indice$TABLA %in% setdiff(lista$partes, lista$nombre), ]
  }
  indice <- indice[gobierno_orden_natural(indice$TABLA), ]
  rownames(indice) <- NULL
  indice
}

gobierno_diccionario_unido <- function(diccionario, unidas) {
  for (lista in unidas) {
    primera <- diccionario$COLUMNA[diccionario$TABLA %in% lista$principales[1]]
    sobran <- diccionario$TABLA %in% lista$desglose |
      (diccionario$TABLA %in% lista$principales[-1] & diccionario$COLUMNA %in% primera)
    diccionario <- diccionario[!sobran, ]
    diccionario$TABLA[diccionario$TABLA %in% lista$principales] <- lista$nombre
  }
  rownames(diccionario) <- NULL
  diccionario
}

# Tablas que solo estan en los microdatos -------------------------------------------------

# Tablas de un tema con datos abiertos (CSV) que el INEGI publica solo en los
# microdatos (DBF) de la misma edicion. Son tres del censo de derechos humanos
# estatal de 2017: los zip en CSV de sus temas traen el diccionario y los
# catalogos de esas tablas, pero no las tablas. La funcion las lee del DBF
# (decision del autor, 25-dic). En los demas temas de 2017 a 2019, los dos
# formatos traen las mismas tablas.
gobierno_solo_dbf <- function(programa, year, base) {
  if (!identical(paste(programa, year), "cndhe 2017")) {
    return(character())
  }
  switch(
    base,
    estruc_organizacional = "desccons",
    recursos_presupuestal = "presfunc",
    funciones_especificas = "infoesta",
    character()
  )
}

# Archivo de microdatos (DBF) del tema elegido: el que tiene su mismo nombre.
gobierno_tema_dbf <- function(programa, elegido) {
  temas <- gobierno_temas(programa, elegido$year, dbf = TRUE)
  temas[temas$modulo == elegido$modulo & temas$archivo == elegido$archivo, ]
}

# Descarga y lectura -----------------------------------------------------------------

# Descarga el archivo de un tema y devuelve lo que pide `tabla`. `estado` solo
# lo usan los censos con un informante por municipio o por entidad.
gobierno_obtener <- function(programa, year, modulo, tema, tabla, estado = NULL) {
  year <- gobierno_validar_year(programa, year)
  modulo <- gobierno_validar_modulo(programa, year, modulo)
  elegido <- gobierno_elegir_tema(programa, year, modulo, tema)
  tabla <- gobierno_validar_tabla(tabla, programa)
  entidades <- gobierno_entidades(estado)
  etiqueta <- paste0("\"", elegido$tema, "\" (", year, ")")
  if (!is.null(entidades)) {
    avisar_archivo_nacional("este tema", entidades, elegido$tamano)
  }

  temporales <- character()
  on.exit(unlink(temporales, recursive = TRUE), add = TRUE)
  descargar <- function(archivo) {
    zip <- inegi_descargar(archivo$url, tamano = archivo$tamano)
    if (!isTRUE(getOption("importinegi.cache", FALSE))) {
      temporales <<- c(temporales, zip)
    }
    zip
  }
  extraer <- function(filas, de = zip) {
    extraido <- gobierno_extraer(de, filas)
    temporales <<- c(temporales, extraido$carpeta)
    extraido$archivos
  }

  zip <- descargar(elegido)
  contenido <- gobierno_contenido(zip, elegido$formato, programa)
  datos <- contenido[contenido$tipo == "datos", ]
  datos <- datos[gobierno_orden_natural(datos$tabla), ]
  if (nrow(datos) == 0) {
    detener(
      "El archivo del tema ", etiqueta, " no contiene tablas en formato ", elegido$formato,
      ". Contiene: ", enumerar(basename(contenido$ruta[contenido$tipo != "carpeta"]), maximo = 15), "."
    )
  }
  con_fuente <- function(resultado, fuente = elegido$url) {
    attr(resultado, "fuente") <- fuente
    resultado
  }
  # Los DBF de agua y de residuos de 2011 traen letras con acento danadas
  acentos <- identical(programa, "cngmd") && year == 2011 && modulo %in% c("agua", "residuos")
  leer <- function(archivo, tabla, formato = elegido$formato) {
    gobierno_leer_cruda(archivo, formato, tabla, acentos = acentos)
  }
  preparar <- function(cruda, tabla, catalogo = FALSE) {
    coma <- paste(programa, year, elegido$archivo, tabla, sep = "/") %in% gobierno_tablas_coma()
    nombres_mayusculas(gobierno_preparar(cruda, programa, modulo, coma = coma, catalogo = catalogo))
  }

  if (identical(tabla, "catalogos")) {
    filas <- contenido[contenido$tipo == "catalogo", ]
    filas <- filas[gobierno_orden_natural(filas$tabla), ]
    if (nrow(filas) == 0) {
      detener("El archivo del tema ", etiqueta, " no incluye cat\u00e1logos.")
    }
    archivos <- extraer(filas)
    catalogos <- lapply(seq_len(nrow(filas)), function(i) {
      preparar(leer(archivos[i], filas$tabla[i]), filas$tabla[i], catalogo = TRUE)
    })
    names(catalogos) <- filas$tabla
    return(con_fuente(catalogos))
  }

  # Tablas que ofrece el tema: las del zip, con las listas de municipios unidas, y
  # las que solo estan en los microdatos
  unidas <- gobierno_unir_listas(programa, year, datos$tabla, function(nombre) {
    leer(extraer(datos[match(nombre, datos$tabla), ]), nombre)
  })
  solo_dbf <- setdiff(gobierno_solo_dbf(programa, year, elegido$base), datos$tabla)
  nombres <- gobierno_nombres_unidos(c(datos$tabla, solo_dbf), unidas)
  indice_del_tema <- function() {
    fila <- contenido[contenido$tipo == "indice", ]
    indice <- if (nrow(fila) > 0) {
      gobierno_indice(c(datos$tabla, solo_dbf), extraer(fila[1, ]), programa)
    } else {
      # Si el diccionario no se puede extraer, las tablas se devuelven sin descripcion
      filas <- contenido[contenido$tipo == "diccionario", ]
      archivos <- if (nrow(filas) > 0) tryCatch(extraer(filas), error = function(e) character())
      gobierno_indice_diccionario(c(datos$tabla, solo_dbf), archivos, programa, year)
    }
    gobierno_indice_unido(indice, unidas)
  }

  if (identical(tabla, "indice")) {
    gobierno_avisar_listas(programa, unidas)
    return(con_fuente(indice_del_tema()))
  }
  if (identical(tabla, "diccionario")) {
    filas <- contenido[contenido$tipo == "diccionario", ]
    filas <- filas[gobierno_orden_natural(basename(filas$ruta)), ]
    diccionario <- if (nrow(filas) > 0) gobierno_diccionario(extraer(filas), datos$tabla, programa, year) else NULL
    if (is.null(diccionario)) {
      detener(
        "El diccionario de datos del tema ", etiqueta, " no es una tabla: el INEGI lo publica ",
        "como tabla desde la edici\u00f3n ", gobierno_dato(programa, "documentado"),
        ". En las ediciones anteriores es un documento que ",
        "viene dentro del archivo del tema: ", elegido$url
      )
    }
    gobierno_avisar_listas(programa, unidas)
    return(con_fuente(gobierno_diccionario_unido(diccionario, unidas)))
  }

  if (!is.null(tabla)) {
    ajenas <- setdiff(tabla, nombres)
    for (lista in unidas) {
      if (any(lista$partes %in% ajenas)) {
        detener(
          "`tabla = ", enumerar(intersect(ajenas, lista$partes)), "` no se pide aparte: el INEGI publica esa lista ",
          "de municipios en ", enumerar_y(lista$partes), ", y ", programa, "() las une. Usa `tabla = ",
          comillas(lista$nombre), "`."
        )
      }
    }
    if (length(ajenas) > 0) {
      detener(
        "`tabla = ", enumerar(ajenas), "` no es una tabla del tema ", etiqueta, ". Tablas: ",
        enumerar(nombres, maximo = 60), ". Con tabla = \"indice\" se obtiene el contenido de cada una."
      )
    }
    nombres <- tabla
  }
  unidas <- unidas[intersect(nombres, names(unidas))]
  gobierno_avisar_listas(programa, unidas)

  # Archivo, formato y direccion de cada tabla que se lee directo de un zip
  lugares <- datos[match(setdiff(nombres, c(names(unidas), solo_dbf)), datos$tabla), ]
  lugares$archivo <- extraer(lugares)
  lugares$formato <- rep(elegido$formato, nrow(lugares))
  lugares$url <- rep(elegido$url, nrow(lugares))
  if (any(solo_dbf %in% nombres)) {
    microdatos <- gobierno_tema_dbf(programa, elegido)
    zip_dbf <- descargar(microdatos)
    filas <- gobierno_contenido(zip_dbf, "dbf", programa)
    filas <- filas[filas$tipo == "datos" & filas$tabla %in% intersect(solo_dbf, nombres), ]
    faltan <- setdiff(intersect(solo_dbf, nombres), filas$tabla)
    if (length(faltan) > 0) {
      detener("La tabla ", enumerar(faltan), " no est\u00e1 en ", basename(microdatos$url), ".")
    }
    filas$archivo <- extraer(filas, zip_dbf)
    filas$formato <- rep("dbf", nrow(filas))
    filas$url <- rep(microdatos$url, nrow(filas))
    lugares <- rbind(lugares, filas)
  }

  sin_clave <- character()
  varias <- character()
  tablas <- lapply(nombres, function(nombre) {
    lugar <- lugares[match(nombre, lugares$tabla), ]
    cruda <- if (nombre %in% names(unidas)) {
      unidas[[nombre]]$datos
    } else {
      leer(lugar$archivo, nombre, lugar$formato)
    }
    leida <- preparar(cruda, nombre)
    if (gobierno_varias_preguntas(leida)) {
      varias <<- c(varias, nombre)
    }
    if (!is.null(entidades)) {
      filtrada <- gobierno_filtrar_entidades(leida, entidades, programa, modulo)
      if (is.null(filtrada)) {
        sin_clave <<- c(sin_clave, nombre)
      } else {
        leida <- filtrada
      }
    }
    con_fuente(leida, if (nombre %in% solo_dbf) lugar$url else elegido$url)
  })
  names(tablas) <- nombres
  if (length(sin_clave) > 0) {
    message(
      "Sin clave geogr\u00e1fica, se devuelve completa: ", enumerar(sin_clave, maximo = 20),
      ". `estado` no puede elegir sus filas."
    )
  }
  gobierno_avisar_preguntas(varias, year, contenido$tabla[contenido$tipo == "catalogo"])
  if (!is.null(tabla) && length(tabla) == 1) {
    return(tablas[[1]])
  }
  indice <- indice_del_tema()
  indice <- indice[match(nombres, indice$TABLA), ]
  rownames(indice) <- NULL
  attr(tablas, "indice") <- indice
  con_fuente(tablas, unique(c(elegido$url, lugares$url)))
}
