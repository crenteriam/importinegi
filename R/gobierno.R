# Censos nacionales de gobierno: motor compartido --------------------------------
#
# El INEGI publica cada censo nacional de gobierno por edicion, modulo y tema.
# Cada tema es un zip con varias tablas, un catalogo por variable codificada y
# un diccionario de datos. Este archivo reune lo que comparten las funciones de
# esos censos: cngmd(), cnge(), cngspspe(), cngf(), cndhe(), cndhf(), cntaippdpe() y
# cntaippdpf().
#
# Los temas salen del registro de archivos del INEGI: el titulo de cada archivo
# es "Modulo|Tema". Se leen los archivos de datos abiertos (CSV); los DBF solo
# se usan en lo que el INEGI no publica como datos abiertos: los modulos de agua
# potable y de residuos solidos del censo municipal de 2011, y las tablas y los
# catalogos que faltan en un tema (gobierno_solo_dbf() y gobierno_catalogos_dbf()).
#
# Lo que cambia de un censo a otro esta en tres funciones: gobierno_programas()
# (siglas de los archivos y primera edicion con indice y diccionario en forma
# de tabla), gobierno_modulos() (los modulos y su titulo, del registro) y
# gobierno_claves() (claves geograficas). Las listas de municipios que el INEGI
# publica por partes estan en gobierno_listas(), y los errores de sus archivos que se
# corrigen, en gobierno_viene_doble() y gobierno_nombres_cambiados(). Las demas reciben
# el censo en `programa`.

# Programas, modulos y temas ----------------------------------------------------

# Censos de gobierno que descarga el paquete: la funcion y su proyecto en el
# registro. `sufijo` reconoce las siglas del censo con la edicion al final del
# nombre de un archivo ("_cngmd2025", "_cndhe2021"). `documentado` es la primera
# edicion en que el INEGI publica el indice de tablas y el diccionario de datos
# como tablas; antes, el diccionario es un documento.
gobierno_programas <- function() {
  data.frame(
    programa = c("cngmd", "cnge", "cngspspe", "cngf", "cndhe", "cndhf", "cntaippdpe", "cntaippdpf"),
    proyecto = c("cngmd", "cnge", "cngspspe", "cngf", "cndhe", "cndhf", "cntaippdpe", "cntaippdpf"),
    # Una tabla del censo estatal de 2023 lleva un guion bajo de mas
    # ("prospmai_cnge_2023"). Los archivos del registro de datos estadisticos de 2023
    # llevan ademas sus propias siglas ("eds1_8_rdesotaf_cntaippdpf2023"), y los de los dos
    # registros del censo federal, las suyas ("prog_sociales_rdeps_cngf2024" y
    # "contrataciones_publicas_rdecp_cngf2025")
    sufijo = c("_cng[a-z]+[0-9]{3,4}$", "_cnge_?[0-9]{4}$", "_cngspspe[0-9]{4}$", "(_rde(ps|cp))?_cngf[0-9]{4}$",
               "_cndhe[0-9]{4}$", "_cndhf[0-9]{4}$", "_cntaippdpe[0-9]{4}$", "(_rdesotaf)?_cntaippdpf[0-9]{4}$"),
    documentado = c(2021L, 2021L, 2020L, 2020L, 2020L, 2020L, 2020L, 2020L),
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
#   - CNGSPSPE: "1. Administracion publica de la entidad", "Administracion publica de la
#     entidad federativa".
#   - CNGF: el INEGI dividio la Administracion Publica Federal en tres o cuatro modulos hasta
#     2024 ("Estructura organizacional, recursos humanos...", "Recursos presupuestales...",
#     "Tramites y servicios", "Administracion de archivos...") y los reunio en uno en 2025.
#     Aqui es uno en todas las ediciones (decision del autor, 30-dic). El de Petroleos
#     Mexicanos y la Comision Federal de Electricidad existe desde 2020 ("Empresas productivas
#     del Estado...", "Empresas publicas del Estado..."), y los dos registros de datos
#     estadisticos, desde 2023.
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
# que muestra bases_importinegi(). Dos archivos del CNGSPSPE tienen un espacio en su
# nombre ("sp_ infraestructura", de 2012), que tampoco lo distingue.
gobierno_identificador <- function(archivo, programa = "cngmd") {
  nombre <- gsub(" ", "", tolower(archivo), fixed = TRUE)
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

  archivo <- gsub("%20", " ", basename(filas$ruta), fixed = TRUE)
  formato <- filas$formato
  # El INEGI lista el medio ambiente de 2017 del CNGSPSPE solo entre los microdatos, pero las
  # nueve tablas y los catalogos de su zip estan en CSV
  formato[programa == "cngspspe" & archivo == "Medio_amb_cngspspe2017"] <- "csv"
  temas <- data.frame(
    year = edicion,
    modulo = modulo,
    # Once titulos del CNGSPSPE traen espacios duros
    tema = trimws(gsub(" +", " ", gsub("\u00a0", " ", tema, fixed = TRUE))),
    base = gobierno_identificador(archivo, programa),
    archivo = archivo,
    formato = formato,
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
# sistema penitenciario de las entidades, y despues lo dividio en tres. Los errores de
# cnge() y de cngspspe() remiten de una a otra (decision del autor, 28-dic).
gobierno_nota_year <- function(programa, year) {
  if (identical(programa, "cnge") && year %in% 2011:2020) {
    return(paste0(
      "De 2011 a 2020, el INEGI levant\u00f3 en su lugar el Censo Nacional de Gobierno, Seguridad P\u00fablica y ",
      "Sistema Penitenciario Estatales (CNGSPSPE), que se descarga con cngspspe(). "
    ))
  }
  if (identical(programa, "cngspspe") && year > 2020) {
    return(paste0(
      "Desde 2021, el INEGI levanta en su lugar tres censos. El de Gobiernos Estatales (CNGE) se descarga con cnge(); ",
      "los de Seguridad P\u00fablica Estatal (CNSPE) y de Sistema Penitenciario Estatal (CNSIPEE), el paquete ",
      "todav\u00eda no los descarga. "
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
      "El m\u00f3dulo \"", buscado, "\" no existe en la edici\u00f3n ", year, ". ",
      gobierno_nota_modulo(programa, year, buscado), disponibles,
      " Consulta los temas de cada edici\u00f3n con bases_importinegi(\"", programa, "\")."
    )
  }
  buscado
}

# Aclaracion de ese error cuando lo que se busca esta en otro modulo de la misma edicion: el
# censo federal da a Petroleos Mexicanos y a la Comision Federal de Electricidad un modulo
# propio desde 2020.
gobierno_nota_modulo <- function(programa, year, modulo) {
  if (identical(c(programa, modulo), c("cngf", "empresas")) && year < 2020) {
    return(paste0(
      "De 2017 a 2019, Petr\u00f3leos Mexicanos y la Comisi\u00f3n Federal de Electricidad est\u00e1n en las mismas ",
      "tablas que las dem\u00e1s instituciones, en el m\u00f3dulo \"administracion\". "
    ))
  }
  ""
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
# separador de carpetas. Algunas estan mal escritas: "conunto_de_datos", "catalogo" y
# "diccioncario_de_datos" (CNGSPSPE de 2017 y 2018; "catalogo", tambien en el CNGMD de
# 2015). `original` es el nombre con que el zip guarda el archivo y `ruta`, el mismo
# nombre con "/" como separador. Las bitacoras de cambios que algunos temas traen en la
# carpeta de las tablas no son tablas del censo ("m2s8p1_cndhf2021_bitacora_de_cambios.csv" y
# "dt_titul_bitcambios_cngf2019.csv"). En la estructura organizacional de 2019 del CNGF, el
# diccionario de otro tema esta en la carpeta de los catalogos, y tampoco es uno de ellos. En
# los demas censos no hay ningun archivo asi (revisado el 30 de diciembre de 2026 en sus zip).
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

  catalogo <- en("cat.{1,2}logos?") & extension == formato & !startsWith(tolower(archivo), "diccionario")
  diccionario <- en("diccionc?ario[^/]*") & extension == "csv"
  datos <- (en("conj?unto_de[_ ]datos") | en("bases?[ _](de[ _])?datos")) & extension == formato
  if (!any(datos)) {
    ajenas <- en("(metadatos|modelo[^/]*|descripcion[^/]*)")
    datos <- extension == formato & !catalogo & !diccionario & !ajenas
  }
  datos <- datos & !grepl("bitacora_de_cambios|_bitcambios_", tolower(archivo))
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
#
# `year` solo hace falta en el CNGSPSPE, donde ubic_geo cambia de significado.
gobierno_claves <- function(programa = "cngmd", modulo = NULL, year = NULL) {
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
    # En su antecesor, de 2011 a 2020, informa tambien la administracion publica de cada
    # entidad. Su clave esta en todas las tablas menos en las listas de municipios de
    # 2012 y 2013 (car_gdel), donde la dicen los dos primeros digitos del municipio. Se
    # llama entidad hasta 2019 y entidad_a o entidad_b en 2020; en medio ambiente de
    # 2018 y 2019 cambia de una tabla a otra (entidad_am, entidad_ma, entidadd, ent,
    # ent_certif, ento_otr_f). ubic_geo es la clave del municipio (5 digitos) desde 2012;
    # en 2011 es la de la entidad (2), y ninguna tabla trae municipios. No son claves
    # id_mun, que es el numero de la fila, ni municipi, municip1 y nom_mun, que son
    # nombres (revisado el 28 de diciembre de 2026 en las 3,460 tablas).
    cngspspe = if (identical(as.integer(year), 2011L)) {
      list(informante = list(patron = "^(entidad|ubic_geo)$", ancho = 2))
    } else {
      list(
        informante = list(patron = "^(entidad(_a|_b|_am|_ma|d)?|ent|ent_certif|ento_otr_f)$", ancho = 2),
        municipio = list(patron = "^(ubic_geo|ubicageo_[a-z]+)$", ancho = 5),
        mun = list(patron = "^(idmunici|cve_mun|codigo_mun)$", ancho = 3),
        localidad = list(patron = "^cve_loc$", ancho = 4)
      )
    },
    # El censo de gobierno federal no tiene un informante por entidad: cada fila es de una
    # institucion. Las claves de un lugar estan en las listas de incidentes de Petroleos
    # Mexicanos y de la Comision Federal de Electricidad y en las de bienes inmuebles
    # (enticve1 y municve1, desde 2023), en la poblacion atendida por los programas sociales
    # (id_municipio, de 5 digitos) y en los contratos (entidad_federativa, sin ceros a la
    # izquierda). En dos tablas de 2025 (m2s1p31cp4 y m2s2p31cp4), enticve1 trae el nombre de
    # la entidad y entifed1, su clave: asi las describe su diccionario, y no cambian (revisado
    # el 30 de diciembre de 2026 en las 1,393 tablas).
    cngf = list(
      municipio = list(patron = "^id_municipio$", ancho = 5),
      entidad = list(patron = "^(enticve[0-9]*|entidad_federativa)$", ancho = 2),
      mun = list(patron = "^municve[0-9]*$", ancho = 3)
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
# Los telefonos y sus extensiones, en los censos que los traen: son la columna telefo1 (y
# extenci1) y, en los residuos de 2019 del municipal, las que terminan en _tel y en
# _lada. Un telefono no es una cantidad, y sin esta regla era numero en 26 tablas y
# texto en las demas, que traen siglas, extensiones o dos telefonos (revisado el 28 de
# diciembre de 2026 en las 14,278 tablas en CSV de los seis censos). No son telefonos
# las columnas sistelef_d ni las que terminan en num_telefonico, que son cantidades. El
# CNGSPSPE no trae telefonos, y ahi tot_tel (2011) es cuantas lineas hay.
#
# Las coordenadas, en todos los censos menos los dos de la version 2.0.0: la longitud
# puede traer un cero a la izquierda ("-099.186492"), la edicion 2020 de los de
# transparencia escribe los decimales con dos puntos y la edicion 2018 del de
# derechos humanos estatal y del CNGSPSPE (latitud, longitud) mezcla decimales con
# grados, minutos y segundos. Y, en el registro de datos estadisticos de transparencia de 2023, los
# identificadores con que se unen sus tablas. Sin esta regla, el tipo de una columna
# dependeria de los valores de cada tabla: el folio de las solicitudes seria numero
# en una tabla y texto en otra. Lo mismo vale para los identificadores de los contratos del
# censo de gobierno federal.
gobierno_texto <- function(programa = "cngmd", modulo = NULL) {
  telefonos <- "^(telefo|extenci)[0-9]*$|^[a-z]+_(tel|lada)$"
  coordenadas <- "^(latitud|longitud?)[0-9]*$"
  if (programa %in% c("cngmd", "cndhf")) {
    return(telefonos)
  }
  if (identical(programa, "cngspspe")) {
    return(coordenadas)
  }
  patrones <- c(coordenadas, telefonos)
  if (identical(programa, "cntaippdpf") && identical(modulo, "registro")) {
    patrones <- c(
      patrones,
      "^(id_sujeto_obligado|ramo|unidad_responsable|folio_solicitud|folio_solicitud_impugnada)$"
    )
  }
  if (identical(programa, "cngf") && identical(modulo, "contrataciones")) {
    patrones <- c(patrones, "^(id_contrato|codigo_expediente|numero_procedimiento|ramo|unidad_responsable)$")
  }
  patrones
}

# Columnas de una tabla que son claves geograficas, por tipo.
gobierno_columnas_clave <- function(datos, programa = "cngmd", modulo = NULL, year = NULL) {
  lapply(gobierno_claves(programa, modulo, year), function(clave) {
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
# (revisado el 25 de diciembre de 2026 en las 1,704 tablas del censo). Tambien vienen asi 117
# bienes inmuebles de 2025 del censo de gobierno federal: "34999", en la entidad "34", que
# el catalogo llama "No identificado". Por su colonia, casi todos estan en el extranjero.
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
# traen. En dos columnas del CNGSPSPE de 2017, la sigla esta escrita "Na" (442 celdas).
#
# En un catalogo, "No aplica" no es un dato que falta, sino el significado de un
# codigo (el 0, en casi todos): se conserva, y solo las celdas sin texto pasan a
# ser NA. Lo traen 2,952 de los 7,442 catalogos en CSV de cngmd(), cndhf() y
# cntaippdpf() (leidos el 24 de diciembre de 2026), 490 de los 1,495 de cndhe() (el
# 25), 544 de los 1,580 de cntaippdpe() (el 26), 1,526 de los 3,354 de cnge() (el 28) y
# 1,593 de los 5,348 de cngspspe() (ese mismo dia).
gobierno_no_aplica <- function(datos, programa = "cngmd", catalogo = FALSE) {
  siglas <- c("", "NA", if (identical(programa, "cngspspe")) "Na")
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

# Quita el signo de pesos y las comas de miles de las cantidades que el INEGI escribe con ellos
# en los dos registros del censo de gobierno federal ("$36,570.00"): el monto de 24,948 de los
# 179,592 contratos de la edicion 2024; en los programas sociales, el presupuesto y la poblacion
# atendida (2023 y 2024) y la poblacion por municipio (2024). Sin esto, la columna es texto, y al
# convertirla en numero se pierden esas celdas. Solo cambia el valor que es, completo, una
# cantidad escrita asi: "No identificado" se queda, y con el, la columna como texto (el monto de
# 2023). Decision del autor, 30-dic.
gobierno_quitar_miles <- function(datos, modulo) {
  patron <- switch(
    modulo,
    contrataciones = "^monto_contrato$",
    programas_sociales = paste0(
      "^(presupuesto_ejercido|total_poblacion|",
      "poblacion_atendida_(personas|institucion|pers_moral|territorial|otro_tipo|no_identifi))$"
    ),
    "^$"
  )
  for (columna in grep(patron, tolower(names(datos)))) {
    valores <- datos[[columna]]
    if (is.character(valores)) {
      con_signo <- grepl("^ *[$]? *[0-9]{1,3}(,[0-9]{3})*([.][0-9]+)? *$", valores)
      datos[[columna]][con_signo] <- gsub("[$, ]", "", valores[con_signo])
    }
  }
  datos
}

# Pone la enie que perdieron las colonias de las listas de bienes inmuebles del censo de gobierno
# federal de 2020, 2021 y 2023 ("PE?ASCO", "CA?ADA"): 184 de 187 celdas. En las otras tres falta una
# vocal con acento ("HIST?RICO", "OBREG?N") y se quedan igual (ver texto_poner_letras()). Decision
# del autor, 30-dic.
gobierno_letras_colonias <- function(datos, year) {
  colonias <- which(grepl("^colonia[0-9]*$", tolower(names(datos))))
  if (length(colonias) > 0 && !is.null(year)) {
    datos[colonias] <- texto_poner_letras(datos[colonias], "cngf", "inmuebles", year)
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
gobierno_preparar <- function(datos, programa = "cngmd", modulo = NULL, coma = FALSE, catalogo = FALSE,
                              year = NULL) {
  if (identical(programa, "cngspspe")) {
    datos <- gobierno_nombrar_columnas(datos)
  }
  if (identical(programa, "cngf") && !catalogo) {
    datos <- gobierno_letras_colonias(gobierno_quitar_miles(datos, modulo %||% ""), year)
  }
  datos <- gobierno_no_aplica(datos, programa, catalogo)
  columnas <- gobierno_columnas_clave(datos, programa, modulo, year)
  claves <- gobierno_claves(programa, modulo, year)
  for (tipo in names(columnas)) {
    for (columna in columnas[[tipo]]) {
      datos[[columna]] <- gobierno_rellenar(datos[[columna]], claves[[tipo]]$ancho)
    }
  }
  if (programa %in% c("cndhe", "cngf") && length(columnas$entidad) > 0) {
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

# Nombres de las columnas de dos tablas de medio ambiente del CNGSPSPE de 2019, sin el tipo
# de dato que les dejo el programa con que se exportaron: "entidad_ma,C,254" pasa a ser
# "entidad_ma". Una tercera (tr_spe19m4_p3_a_16_mun_c) trae al final una columna vacia y sin
# nombre, que se quita. Las demas tablas del censo no cambian.
gobierno_nombrar_columnas <- function(datos) {
  names(datos) <- sub(",[CN],[0-9]+(,[0-9]+)?$", "", names(datos))
  sobra <- is.na(names(datos)) | !nzchar(names(datos))
  sobra[sobra] <- vapply(datos[sobra], function(valores) all(is.na(valores)), logical(1))
  if (any(sobra)) datos[!sobra] else datos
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
                                coma = FALSE, acentos = FALSE, catalogo = FALSE, year = NULL) {
  datos <- gobierno_leer_cruda(archivo, formato, tabla, acentos = acentos)
  nombres_mayusculas(gobierno_preparar(datos, programa, modulo, coma = coma, catalogo = catalogo, year = year))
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
gobierno_entidad_fila <- function(datos, programa = "cngmd", modulo = NULL, year = NULL) {
  columnas <- gobierno_columnas_clave(datos, programa, modulo, year)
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
gobierno_filtrar_entidades <- function(datos, entidades, programa = "cngmd", modulo = NULL, year = NULL) {
  entidad <- gobierno_entidad_fila(datos, programa, modulo, year)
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
# diciembre de 2026). En los 361 del CNGSPSPE, 2,660 de 2,717; otras 44 se describen
# con gobierno_indice_ambiente() (28 de diciembre).
gobierno_indice_diccionario <- function(tablas, archivos, programa, year) {
  descripciones <- gobierno_descripciones(archivos, programa)
  nombres <- tablas
  otros <- gobierno_otro_nombre(programa, year)
  cambian <- tablas %in% names(otros)
  nombres[cambian] <- otros[tablas[cambian]]
  contenido <- descripciones$texto[match(nombres, descripciones$tabla)]
  faltan <- is.na(contenido)
  contenido[faltan] <- gobierno_indice_ambiente(tablas[faltan], programa, year)
  data.frame(TABLA = tablas, CONTENIDO = contenido, stringsAsFactors = FALSE)
}

# Contenido de las tablas de medio ambiente del CNGSPSPE de 2016 y de 2017, que su
# diccionario no describe (es un libro de Excel en 2016 y un PDF en 2017). Se usan textos
# del INEGI (decision del autor, 28-dic): en 2016, el titulo de la seccion del cuestionario
# a la que pertenece cada tabla, que dice su nombre ("secc_iii_2_05" es de la III); en
# 2017, lo que dice de la misma tabla el diccionario de 2018, sin el año.
gobierno_indice_ambiente <- function(tablas, programa, year) {
  contenido <- rep(NA_character_, length(tablas))
  if (!identical(programa, "cngspspe") || length(tablas) == 0) {
    return(contenido)
  }
  if (year == 2016) {
    secciones <- c(
      "Planeaci\u00f3n estatal de medio ambiente",
      "Gasto estatal en medio ambiente",
      "Agua potable y saneamiento",
      "Suelo, uso de suelo y edificaciones",
      "Residuos",
      "Energ\u00eda",
      "Atm\u00f3sfera",
      "Biodiversidad y ecosistemas",
      "Cambio clim\u00e1tico",
      "Asentamientos humanos, ciudades resilientes y sostenibles",
      "Educaci\u00f3n ambiental",
      "Procuraci\u00f3n de justicia ambiental",
      "Compras verdes",
      "Administraci\u00f3n p\u00fablica sostenible",
      "Otros",
      "Gobierno, medio ambiente y sector productivo",
      "Auditor\u00edas ambientales",
      "Certificaci\u00f3n ambiental",
      "Monitoreo ambiental",
      "Transporte y movilidad urbana"
    )
    seccion <- sub("^secc_([ivx]+)_[0-9]+_[0-9]+$", "\\1", tablas)
    contenido <- secciones[match(seccion, tolower(utils::as.roman(seq_along(secciones))))]
  }
  if (year == 2017) {
    textos <- c(
      p1_01_princ = "a la gesti\u00f3n de servicios estatales de medio ambiente.",
      p2_5_a_38_c = paste0(
        "a los programas o acciones en materia de administraci\u00f3n p\u00fablica sostenible realizados, ",
        "los montos del gasto ejercido, las fuentes de financiamiento, as\u00ed como los tipos de ",
        "asociaci\u00f3n establecidos para su ejecuci\u00f3n."
      ),
      p2_5_a_38_mun_c = paste0(
        "a los municipios de aplicaci\u00f3n de programas o acciones realizados en materia de ",
        "administraci\u00f3n p\u00fablica sostenible."
      ),
      p2_12g = paste0(
        "a los Planes de Manejo de Residuos de Manejo Especial que ten\u00eda vigentes el gobierno estatal ",
        "al cierre del a\u00f1o."
      ),
      p4 = paste0(
        "al nombre y el objetivo de los proyectos o acciones ejecutados para impulsar la sostenibilidad de ",
        "las actividades productivas que se desarrollan en el estado."
      ),
      p5_02 = "a los temas contenidos en el Sistema de Informaci\u00f3n Ambiental.",
      p8 = paste0(
        "a la cantidad de auditor\u00edas realizadas en materia ambiental por tema, especificando el ",
        "n\u00famero de auditor\u00edas realizadas con personal propio, as\u00ed como por un externo ",
        "certificado, y el nombre de la instancia auditada."
      ),
      p9_01 = paste0(
        "al nombre de las instituciones de la administraci\u00f3n estatal que cuentan con certificaci\u00f3n ",
        "ambiental, especificando el tipo, el periodo de vigencia, as\u00ed como el nombre del certificador."
      ),
      p10_1 = paste0(
        "al nombre del proyecto o programa de monitoreo ambiental ejecutado y una descripci\u00f3n breve de ",
        "la metodolog\u00eda utilizada."
      )
    )
    propias <- match(sub("^tr_spe17m4_", "", tablas), names(textos))
    hay <- !is.na(propias)
    contenido[hay] <- paste(
      "Contiene variables que caracterizan a las entidades federativas de acuerdo", textos[propias[hay]]
    )
  }
  contenido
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
#
# En tres diccionarios del CNGSPSPE de 2018, la descripcion no va entre comillas y trae
# comas: leida por celdas queda cortada en la primera, igual en varias tablas. En uno de
# ellos, ademas, unas comillas sin cerrar juntan varios renglones en una celda. Esas
# descripciones ocupan un renglon completo, y se toman de ahi antes que de las celdas.
gobierno_descripciones <- function(archivos, programa = "cngmd") {
  sin_comillas <- "^ *(archivos?|tabla) ?:[^\"]*,[^\"]*[)][ .,]*$"
  celdas <- lapply(archivos, function(archivo) {
    texto_ordenar(tryCatch(
      suppressWarnings(c(
        sub("[ ,]+$", "", useBytes = TRUE, grep(
          sin_comillas, readLines(archivo, encoding = "UTF-8", warn = FALSE), ignore.case = TRUE, value = TRUE, useBytes = TRUE
        )),
        scan(archivo, what = "", sep = ",", quote = "\"", encoding = "UTF-8", quiet = TRUE)
      )),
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
  # El diccionario de 2018 llama a las tablas de medio ambiente como en 2017
  ambiente <- c(
    "p1_01_princ", "p2_12g", "p2_5_a_38_c", "p2_5_a_38_mun_c", "p4", "p5_02", "p8", "p8_5", "p9_01", "p10_1"
  )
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
    "cngspspe 2011" = c(disp_seg = "disp_segu", inf_adol = "infra_adol"),
    "cngspspe 2015" = c(ainf_pen = "sinf_pen"),
    "cngspspe 2017" = c(pc_cc_ord = "pc_cc"),
    "cngspspe 2018" = stats::setNames(paste0("tr_spe17m4_", ambiente), paste0("tr_spe18m4_", ambiente)),
    "cngspspe 2019" = c(coman = "coma_dan"),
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
#
# En el CNGSPSPE son 220 tablas de 2012 a 2016 (24, 27, 37, 46 y 86) y 13 de las 43 de
# 2011, donde la columna tiene otro nombre en cada una (revisado el 28 de diciembre).

# Columna que dice a que pregunta pertenece cada fila de una tabla.
gobierno_columna_pregunta <- function(programa, year, tabla) {
  if (!identical(paste(programa, year), "cngspspe 2011")) {
    return("ESTRUCTU")
  }
  columnas <- c(
    prot_civ = "CTRL_DES", rec_hum = "C_TOT_PE", rec_mat = "CTRL_TOT", rec_pres = "C_TOT_EG", ejer_fn = "CTR_TINT",
    rec_h_sp = "CL_PL_SP", inf_adol = "CTL_IADO", adolesc = "CTL_ADOL", inf_prec = "CTL_INRE", pob_recl = "CTL_POB",
    ej_funjc = "CTL_PROC", infra_jc = "CTL_INFR", rec_h_jc = "CTL_PERS"
  )
  if (tabla %in% names(columnas)) columnas[[tabla]] else "ESTRUCTU"
}

# TRUE si la tabla, ya preparada, trae filas de mas de una pregunta.
gobierno_varias_preguntas <- function(datos, columna = "ESTRUCTU") {
  preguntas <- unique(datos[[columna]])
  sum(!is.na(preguntas)) > 1
}

# Aviso de las tablas que se devuelven con varias preguntas. `columnas` son las que las
# distinguen, una por tabla. `catalogos` son los del tema: el que describe la columna se
# llama igual, en minusculas ("estruct" en un tema de 2015), y falta en uno de los 102
# temas que la traen.
gobierno_avisar_preguntas <- function(tablas, year, catalogos, columnas = rep("ESTRUCTU", length(tablas))) {
  if (length(tablas) == 0) {
    return(invisible())
  }
  distintas <- unique(columnas)
  if (length(distintas) == 1) {
    catalogo <- catalogos[catalogos %in% c(tolower(distintas), if (distintas == "ESTRUCTU") "estruct")]
    donde <- paste0(
      "La columna ", distintas, " dice a qu\u00e9 pregunta pertenece cada fila",
      if (length(catalogo) > 0) paste0(", y el cat\u00e1logo ", comillas(catalogo[1]), " la describe")
    )
  } else {
    donde <- paste0(
      "En cada una, una columna dice a qu\u00e9 pregunta pertenece cada fila: ",
      paste0(columnas, " en ", comillas(tablas), collapse = ", "),
      if (all(tolower(columnas) %in% catalogos)) ". Las describen los cat\u00e1logos que se llaman igual"
    )
  }
  message(
    "En la edici\u00f3n ", year, ", el INEGI re\u00fane varias preguntas del cuestionario en una sola tabla, ",
    "y los totales pueden repetirse. Es el caso de ", enumerar_y(tablas), ". ", donde,
    ". Elige una pregunta antes de sumar."
  )
}

# Claves que vienen con su total y con su desglose ------------------------------------------
#
# Desde 2017, las tablas por delito, por narcotico o por falta civica traen claves de cinco
# digitos, y algunas se desglosan: 20600 es el secuestro, y de 20601 a 20699, sus tipos. La
# tabla trae el total y su desglose, y no dice cuales son totales: quien suma la columna cuenta
# dos veces esos delitos. Con las claves que terminan en 00 o en 999 se obtiene el total que
# publica el INEGI (en 2019, 260,147 presuntos delitos del fuero comun en los gobiernos
# estatales; la columna completa suma 413,984). Las que terminan en 999 son los casos no
# especificados, que no son parte de un desglose.
#
# Tres tablas traen un nivel mas: 10000 es la suma de 10100 a 19900, y 10100, la de 10101 a
# 10109. Son las de los tramites del registro publico (cnge(), 2021 y 2022) y la de los
# incidentes de las llamadas de emergencia (cngmd(), 2021). En ellas solo se suman las que
# terminan en 0000: con las que terminan en 00 se contarian dos veces casi todas.
#
# La funcion devuelve la tabla como la publica el INEGI y lo avisa, con la regla que le toca
# (decision del autor, 28-dic). Comprobado el 29 de diciembre de 2026 en todas las tablas de
# los tres censos.

# TRUE si las tablas de una edicion pueden traer esas claves.
gobierno_con_desglose <- function(programa, year) {
  programa %in% c("cngmd", "cnge", "cngspspe") && year >= 2017
}

# Columnas de una tabla, ya preparada y con todas sus filas, cuyas claves traen el total y su
# desglose, con el bloque de cada una (ver gobierno_bloque_desglose()). Se reconocen por la
# forma de las claves y no por el nombre de la columna, que tiene mas de quince: todas son de 5
# o 6 digitos. `claves` son las columnas geograficas de la tabla.
gobierno_columnas_desglose <- function(datos, claves = character()) {
  columnas <- setdiff(names(datos), c(claves, "ESTRUCTU"))
  bloques <- vapply(columnas, function(columna) {
    codigos <- gobierno_numeros(unique(datos[[columna]]))
    codigos <- codigos[!is.na(codigos)]
    if (length(codigos) < 5 || any(codigos < 10000 | codigos >= 1e6 | codigos != floor(codigos))) {
      return(NA_integer_)
    }
    bloque <- gobierno_bloque_desglose(codigos)
    if (is.na(bloque) ||
        !gobierno_totales_suman(datos[setdiff(columnas, columna)], gobierno_numeros(datos[[columna]]), bloque)) {
      return(NA_integer_)
    }
    bloque
  }, integer(1))
  bloques[!is.na(bloques)]
}

# Tamano del bloque de claves que suma cada total: 100 si 20600 es la suma de 20601 a 20699, o
# 10000 si, un nivel mas arriba, 10000 es la suma de 10100 a 19900. NA si ninguna clave es la
# suma de otras o si a alguna le falta su total. Las que no tienen total terminan en 999.
gobierno_bloque_desglose <- function(codigos) {
  con_total <- function(bloque) codigos %/% bloque %in% (codigos[codigos %% bloque == 0] %/% bloque)
  completo <- function(bloque) all(con_total(bloque) | codigos %% 1000 == 999)
  for (bloque in c(10000L, 100L)) {
    if (any(con_total(bloque) & codigos %% bloque != 0)) {
      return(if (completo(bloque) && completo(100)) bloque else NA_integer_)
    }
  }
  NA_integer_
}

# Las partes que se suman directamente en el total de su bloque: en el de 10000, sin las que ya
# estan en el total de un bloque de 100 (de 10101 a 10109, que ya suma 10100).
gobierno_partes_desglose <- function(codigos, bloque) {
  parte <- !is.na(codigos) & codigos %% bloque != 0
  if (bloque > 100) {
    totales <- unique(codigos[parte & codigos %% 100 == 0])
    parte <- parte & (codigos %% 100 == 0 | !(codigos %/% 100) %in% (totales %/% 100))
  }
  parte
}

# Valores de una columna como numeros: las siglas y los textos pasan a ser NA.
gobierno_numeros <- function(valores) {
  if (is.character(valores)) {
    valores[!grepl("^-?[0-9]+([.][0-9]+)?$", valores)] <- NA
    valores <- as.numeric(valores)
  }
  if (is.numeric(valores)) valores else rep(NA_real_, length(valores))
}

# TRUE si alguna columna de `valores` trae cantidades, es decir, si en ella los totales no son
# menores que la suma de su desglose (pueden ser mayores, porque algunas partes traen NSS).
# Siete tablas de cngmd() y de cnge() traen claves de la misma forma con respuestas de si o no
# (compelec_a, compelec_b, tiprep_a y tipdelit_e, de 2021 a 2025): ahi el 1 del total y los de
# sus partes no son cantidades, no hay nada que sumar y no se avisa. Solo cuentan los totales
# con dos partes o mas, y basta con la mayoria. Se acepta una diferencia de 5 %, porque en unos
# cuantos informantes el total no llega a la suma de su desglose (en tres tablas, de 2021 y
# 2022, el total del pais queda abajo por eso).
gobierno_totales_suman <- function(valores, codigos, bloque = 100) {
  grupo <- codigos %/% bloque
  total <- !is.na(codigos) & codigos %% bloque == 0
  parte <- gobierno_partes_desglose(codigos, bloque)
  partes <- tapply(codigos[parte], grupo[parte], function(partes) length(unique(partes)))
  grupos <- intersect(as.numeric(names(partes)[partes > 1]), grupo[total])
  filas <- which(grupo %in% grupos & (total | parte))
  if (length(filas) == 0) {
    return(FALSE)
  }
  de_total <- total[filas]
  lugar <- factor(grupo[filas], levels = grupos)
  for (valor in valores) {
    cantidad <- gobierno_numeros(valor[filas])
    cantidad[is.na(cantidad)] <- 0
    suma <- function(cuales) as.vector(rowsum(cantidad * cuales, lugar))
    desglose <- suma(!de_total)
    if (any(desglose > 0) && mean((suma(de_total) >= 0.95 * desglose)[desglose > 0]) > 0.5) {
      return(TRUE)
    }
  }
  FALSE
}

# Aviso de esas tablas. `columnas` son las que traen las claves, con su bloque, en una lista con
# el nombre de cada tabla, y `ejemplos`, las claves de la primera tabla de cada bloque, con las
# que se arma el ejemplo. Las que tienen reglas distintas para sumar van en mensajes distintos.
gobierno_avisar_desglose <- function(columnas, ejemplos) {
  for (bloque in c(100L, 10000L)) {
    del_bloque <- lapply(columnas, function(columna) names(columna)[columna == bloque])
    del_bloque <- del_bloque[lengths(del_bloque) > 0]
    if (length(del_bloque) > 0) {
      codigos <- sort(unique(gobierno_numeros(ejemplos[[as.character(bloque)]])))
      parte <- gobierno_partes_desglose(codigos, bloque)
      grupo <- codigos %/% bloque
      total <- codigos[codigos %% bloque == 0 & grupo %in% grupo[parte]][1]
      partes <- codigos[parte & grupo == total / bloque]
      escribir <- function(codigo) format(codigo, scientific = FALSE, trim = TRUE)
      message(
        "En ", enumerar_y(names(del_bloque)), ", algunas claves de ", unir_y(unique(unlist(del_bloque))),
        " vienen con su total y con su desglose: ",
        escribir(total), " es la suma de ", escribir(partes[1]),
        if (length(partes) > 1) paste0(if (length(partes) == 2) " y " else " a ", escribir(partes[length(partes)])),
        ". Para sumar, usa solo las que terminan en ", if (bloque == 100) "00 o en 999." else "0000."
      )
    }
  }
  invisible()
}

# Claves «consolidado» del censo federal ----------------------------------------------------
#
# Petroleos Mexicanos y la Comision Federal de Electricidad informan por cada una de sus
# empresas, y las tablas traen ademas una clave con la suma de todas, que el catalogo llama
# «consolidado». El numero no lo dice, y cambia en cada edicion: 7000 y 23700 en 2017, 278 y 283
# en 2025. Quien suma la columna cuenta dos veces a las empresas: en la tabla m4s1p5 de 2024, el
# personal de Petroleos Mexicanos es de 139,515 personas y la columna suma 279,030. Sin esas
# claves salen las cifras que publica el INEGI, en las nueve ediciones.
#
# La funcion devuelve la tabla como la publica el INEGI y lo avisa solo donde el consolidado y las
# empresas traen cantidades (decision del autor, 30-dic). Son 360 de las 479 tablas con esa clave,
# en 62 temas. En las demas no hay nada que sumar (respuestas de si o no, datos de las personas
# titulares) o solo hay dato en uno de los dos: en los archivos de 2025, por ejemplo, las dos
# contestan como una sola institucion. Comprobado el 30 de diciembre de 2026 en las 1,393 tablas.

# Empresa a la que pertenece una institucion, por la descripcion de su catalogo: «cfe», «pemex» o
# un texto vacio. Las que solo la mencionan ("Persona titular de Petroleos Mexicanos
# Consolidado", en los catalogos de quien designa) no son instituciones.
gobierno_empresa <- function(nombres) {
  empresa <- rep("", length(nombres))
  empresa[grepl("^(cfe|comisi.n federal de electricidad)\\b", nombres, ignore.case = TRUE)] <- "cfe"
  empresa[grepl("^(pemex|petr.leos mexicanos)\\b", nombres, ignore.case = TRUE)] <- "pemex"
  empresa
}

# Claves «consolidado» de una tabla, ya preparada, que son la suma de otras de la misma columna:
# una fila por clave, con su columna y su empresa. `catalogos` son los del tema, con el nombre de
# la columna que describen. Se busca en todas las columnas con catalogo, y no por su nombre, que
# tiene mas de diez (INST_APF, INSTITUC_C, INSPEMEX_D).
#
# Las empresas de un consolidado se reconocen por su descripcion, y hasta 2019 por su clave: de
# 7001 a 7099, las del 7000. En la columna que solo tiene las de una, las filas «No especificado»
# y «No identificado» son suyas.
gobierno_consolidados <- function(datos, catalogos) {
  salida <- data.frame(columna = character(), clave = numeric(), empresa = character(), stringsAsFactors = FALSE)
  con_catalogo <- tolower(names(datos)) %in% names(catalogos)
  cantidades <- NULL
  for (columna in names(datos)[con_catalogo]) {
    catalogo <- catalogos[[tolower(columna)]]
    if (ncol(catalogo) < 2) {
      next
    }
    descripcion <- trimws(as.character(catalogo[[2]]))
    empresa <- gobierno_empresa(descripcion)
    total <- nzchar(empresa) & grepl("consolidado[)]?$", descripcion, ignore.case = TRUE)
    claves <- gobierno_numeros(datos[[columna]])
    fila <- match(claves, gobierno_numeros(catalogo[[1]]))
    for (clave in sort(unique(claves[total[fila] %in% TRUE]))) {
      suya <- unique(empresa[fila[claves %in% clave]])
      partes <- if (clave >= 1000 && clave %% 100 == 0) {
        claves > clave & claves < clave + 100
      } else {
        !total[fila] & (empresa[fila] == suya |
          (sum(total) == 1 & grepl("^no (especificado|identificado)$", descripcion[fila], ignore.case = TRUE)))
      }
      cantidades <- cantidades %||% lapply(datos[!con_catalogo], gobierno_numeros)
      if (gobierno_es_consolidado(cantidades, which(claves == clave), which(partes))) {
        salida <- rbind(salida, data.frame(columna = columna, clave = clave, empresa = suya, stringsAsFactors = FALSE))
      }
    }
  }
  salida
}

# TRUE si las filas `total` son la suma de las filas `partes`: si coinciden en alguna columna de
# cantidades mayores que 9 o, si todas son chicas, en la mayor parte. Un 1 en las dos puede ser una
# respuesta («si») y no una cantidad. Se acepta una diferencia de 10 %, porque a veces una empresa no
# da el dato y el consolidado si la cuenta (el presupuesto de Petroleos Mexicanos en 2017 y 2018).
gobierno_es_consolidado <- function(cantidades, total, partes) {
  if (length(total) == 0 || length(partes) == 0) {
    return(FALSE)
  }
  suma <- function(filas) vapply(cantidades, function(valores) sum(valores[filas], na.rm = TRUE), numeric(1))
  arriba <- suma(total)
  abajo <- suma(partes)
  con_dato <- arriba > 0 & abajo > 0
  iguales <- con_dato & abs(arriba - abajo) <= 0.1 * arriba
  any(iguales & arriba > 9) || (any(con_dato) && mean(iguales[con_dato]) > 0.5)
}

# Aviso de esas claves. `consolidados` es la tabla de gobierno_consolidados() de cada tabla, en una
# lista con su nombre. Las tablas con las mismas claves van en un mensaje.
gobierno_avisar_consolidados <- function(consolidados) {
  consolidados <- Filter(nrow, consolidados)
  grupo <- vapply(consolidados, function(tabla) paste(sort(unique(tabla$clave)), collapse = " "), character(1))
  nombres <- c(cfe = "la Comisi\u00f3n Federal de Electricidad", pemex = "Petr\u00f3leos Mexicanos")
  for (claves in unique(grupo)) {
    juntas <- do.call(rbind, consolidados[grupo == claves])
    unicas <- juntas[!duplicated(juntas$clave), ]
    unicas <- unicas[order(unicas$clave), ]
    varias <- nrow(unicas) > 1
    message(
      "En ", enumerar_y(names(consolidados)[grupo == claves]), ", ",
      if (varias) "las claves " else "la clave ", unir_y(format(unicas$clave, scientific = FALSE, trim = TRUE)),
      " de ", unir_y(unique(juntas$columna)), if (varias) " son los consolidados de " else " es el consolidado de ",
      unir_y(paste0(ifelse(seq_along(unicas$empresa) > 1, "de ", ""), nombres[unicas$empresa])),
      ": la suma de sus empresas, que tambi\u00e9n est\u00e1n en ",
      if (sum(grupo == claves) > 1) "esas tablas" else "la tabla", ". Quita sus filas antes de sumar."
    )
  }
  invisible()
}

# Ceros que no son una medicion -------------------------------------------------------------
#
# La poblacion atendida por los programas sociales del censo federal tiene una fila por programa y
# por municipio, pero la mayor parte de los programas no tiene ese dato: su poblacion esta en las
# claves que terminan en 999 (no identificado), por entidad o para todo el pais. En la edicion
# 2023, los municipios de esos programas vienen vacios; en la de 2024 traen un 0. La funcion
# conserva el 0, como lo publica el INEGI, y lo avisa (decision del autor, 30-dic).
gobierno_avisar_ceros <- function(tablas) {
  for (nombre in names(tablas)) {
    datos <- tablas[[nombre]]
    if (!all(c("ID_PROGRAMA_SOCIAL", "ID_MUNICIPIO", "TOTAL_POBLACION") %in% names(datos))) {
      next
    }
    poblacion <- gobierno_numeros(datos$TOTAL_POBLACION)
    municipal <- !endsWith(datos$ID_MUNICIPIO, "999") & !is.na(poblacion)
    con_cero <- unique(datos$ID_PROGRAMA_SOCIAL[municipal])
    con_cero <- setdiff(con_cero, datos$ID_PROGRAMA_SOCIAL[municipal & poblacion > 0])
    if (length(con_cero) > 0) {
      message(
        "En ", comillas(nombre), ", el 0 no siempre quiere decir que no se atendi\u00f3 a nadie: en ", length(con_cero),
        " de los ", length(unique(datos$ID_PROGRAMA_SOCIAL)), " programas, el INEGI no tiene la poblaci\u00f3n por ",
        "municipio. La que tiene est\u00e1 en las claves que terminan en 999 (no identificado)."
      )
    }
  }
  invisible()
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
# desglosa la fila "Resto" y la que describe en el indice la lista completa. `resto` es
# el codigo de esa fila, o NA si la lista no la trae.
#
# En el CNGSPSPE son doce, de seguridad publica (decision del autor, 28-dic). Las de 2017 a
# 2019 son las de presuntos delitos del fuero comun y del federal; las de 2020, las mismas y
# cuatro mas. Ahi la fila "Resto" suma los municipios que no estan entre los mas grandes (de
# 646 a 667 estan en la tabla principal). No se unen las tres de Mando Unico (muniinco y
# municomp en 2017 y 2018; muiincor y muncompe en 2019), porque a la segunda le falta una
# columna. Comprobado el 28 de diciembre de 2026: la fila "Resto" es la suma de su desglose en
# las 22,906 celdas que se pueden comparar, y cada tabla unida conserva los totales.
gobierno_listas <- function(programa, year) {
  lista <- function(nombre, principales = nombre, desglose = paste0(nombre, "a"), descrita = nombre, resto = "998") {
    list(nombre = nombre, principales = principales, desglose = desglose, descrita = descrita,
         partes = c(principales, desglose), resto = resto)
  }
  edicion <- paste(programa, year)
  # Presuntos delitos del fuero comun y del federal: la tabla principal y su desglose
  delitos <- switch(
    edicion,
    "cngspspe 2017" = c(delitofc = "delfccom", delitoff = "delffcop"),
    "cngspspe 2018" = c(delfcubi = "delfccom", delffubi = "delffcop"),
    "cngspspe 2019" = c(delitubi = "deltcomp", delfocur = "deltfcop")
  )
  if (!is.null(delitos)) {
    return(lapply(names(delitos), function(nombre) lista(nombre, desglose = delitos[[nombre]], resto = "999")))
  }
  if (identical(edicion, "cngspspe 2020")) {
    return(list(
      lista("m2p68"), lista("m2p71"), lista("m2p103", resto = NA), lista("m2p114"), lista("m2p118"), lista("m2p122")
    ))
  }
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

# Une las dos partes de una lista de municipios del CNGSPSPE. Se distingue de la anterior
# en tres cosas:
#
#   - Ocho de las doce listas desglosan por delito, y el delito es parte de la clave de cada
#     fila. Su columna se llama a veces distinto en cada parte: queda el nombre de la primera.
#   - Cuatro filas "Resto" de 2017 traen delitos que su desglose no tiene (61, de Chihuahua y
#     de Michoacan), y se quedan. Las que solo traen ceros o siglas salen, aunque su desglose
#     venga sin datos (ocho en m2p68, de 2020). m2p103, de 2020, no trae esa fila: son dos
#     bloques de una misma lista, y `resto` es NA.
#   - Cinco municipios estan en las dos partes, porque el INEGI escribio mal una clave (en
#     2017, 20244 por 20044, 26028 por 26026, 29003 por 29033 y 29004 por 29042; en 2019,
#     32051 por 32047). Se conservan las filas de las dos, como las publica.
#
# Las filas que no son de un municipio (no especificado, no identificado) pueden estar en las
# dos partes: queda la que trae mas datos distintos de cero. Devuelve NULL si las tablas no
# tienen la forma esperada.
gobierno_unir_delitos <- function(principal, desglose, resto) {
  patron <- "^(delitos|te_delit|tipdelit(_b)?|tipodeli)$"
  delito <- which(grepl(patron, tolower(names(principal))))
  distintos <- if (ncol(principal) == ncol(desglose)) which(names(principal) != names(desglose))
  if (ncol(principal) != ncol(desglose) || length(delito) > 1 || !all(distintos %in% delito) ||
      !all(grepl(patron, tolower(names(desglose)[distintos])))) {
    return(NULL)
  }
  names(desglose) <- names(principal)
  claves <- function(datos) {
    filas <- gobierno_lista_filas(datos, "cngspspe")
    if (!is.null(filas)) {
      filas$delito <- if (length(delito) == 1) datos[[delito]] else ""
      filas$clave <- paste(filas$clave, filas$delito)
      filas$especial <- filas$codigo %in% c("000", "997", "998", "999", NA)
    }
    filas
  }
  filas <- claves(principal)
  detalle <- claves(desglose)
  if (is.null(filas) || is.null(detalle)) {
    return(NULL)
  }
  geograficas <- unlist(gobierno_columnas_clave(principal, "cngspspe"), use.names = FALSE)
  valores <- setdiff(names(principal), c(geograficas, names(principal)[delito]))
  con_datos <- function(datos) rowSums(!is.na(gobierno_no_aplica(datos[valores], "cngspspe"))) > 0

  if (!is.na(resto)) {
    con_desglose <- unique(detalle$informante[!detalle$especial])
    es_resto <- filas$codigo %in% resto & filas$informante %in% con_desglose
    if (length(con_desglose) == 0 || !all(con_desglose %in% filas$informante[es_resto])) {
      return(NULL)
    }
    # La fila sale si su desglose trae datos o si ella no trae ninguna cantidad
    grupo <- function(filas) paste(filas$informante, filas$delito)
    desglosadas <- unique(grupo(detalle)[!detalle$especial & con_datos(desglose)])
    con_cantidad <- Reduce(`|`, lapply(principal[valores], function(valor) {
      cantidad <- gobierno_numeros(valor)
      !is.na(cantidad) & cantidad > 0
    }), rep(FALSE, nrow(principal)))
    sobra <- es_resto & (grupo(filas) %in% desglosadas | !con_cantidad)
    principal <- principal[!sobra, , drop = FALSE]
    filas <- filas[!sobra, ]
    sobra <- detalle$codigo %in% resto
    desglose <- desglose[!sobra, , drop = FALSE]
    detalle <- detalle[!sobra, ]
  }

  # Cuantos datos trae cada fila; los que no son cero cuentan mas
  peso <- function(datos) {
    datos <- as.matrix(gobierno_no_aplica(datos[valores], "cngspspe"))
    rowSums(!is.na(datos)) + 100 * rowSums(!is.na(datos) & trimws(datos) != "0")
  }
  lugar <- match(detalle$clave, filas$clave)
  dobles <- which(!is.na(lugar) & detalle$especial)
  mejores <- dobles[peso(desglose[dobles, , drop = FALSE]) > peso(principal[lugar[dobles], , drop = FALSE])]
  quedan <- setdiff(seq_len(nrow(principal)), lugar[mejores])
  entran <- setdiff(seq_len(nrow(desglose)), setdiff(dobles, mejores))
  unida <- rbind(principal[quedan, , drop = FALSE], desglose[entran, , drop = FALSE])
  unida <- unida[order(c(filas$clave[quedan], detalle$clave[entran]), method = "radix"), , drop = FALSE]
  rownames(unida) <- NULL
  unida
}

# Listas de un tema que se pueden unir, con su tabla unida en `datos`. `tablas` son
# las del zip del tema y `leer` lee una por su nombre, sin prepararla. Con `pedidas`, solo
# se unen las listas de esas tablas: las mas largas del CNGSPSPE tardan unos segundos.
gobierno_unir_listas <- function(programa, year, tablas, leer, pedidas = NULL) {
  unidas <- list()
  for (lista in gobierno_listas(programa, year)) {
    if (!all(lista$partes %in% tablas) || lista$nombre %in% setdiff(tablas, lista$partes)) {
      next
    }
    if (!is.null(pedidas) && !any(c(lista$nombre, lista$partes) %in% pedidas)) {
      next
    }
    principales <- lapply(lista$principales, leer)
    lista$datos <- if (identical(programa, "cngspspe")) {
      gobierno_unir_delitos(principales[[1]], leer(lista$desglose), lista$resto)
    } else {
      gobierno_unir_lista(principales, leer(lista$desglose), programa)
    }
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
  con_resto <- vapply(unidas, function(lista) !is.na(lista$resto), logical(1))
  message(
    "El INEGI publica ", if (length(unidas) == 1) "una" else "cada",
    " lista de municipios de este tema en varias tablas, y ", programa, "() las une: ",
    paste(partes, collapse = "; "), ".",
    if (any(con_resto)) " La fila \"Resto de los municipios\" se sustituye por los municipios que suma."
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

# Lo que falta o viene mal en los datos abiertos -------------------------------------------
#
# Hasta 2019, el INEGI publica cada tema dos veces: en datos abiertos (CSV) y en microdatos
# (DBF). Los dos traen lo mismo, salvo en unos cuantos archivos en que los datos abiertos estan
# incompletos o tienen un error. La funcion los corrige con lo que dicen los microdatos de la
# misma edicion (decisiones del autor, 25-dic y 28-dic). En el CNGSPSPE se compararon asi 2,702
# tablas y 4,540 catalogos, celda por celda, el 28 de diciembre de 2026.
#
# Si el INEGI corrige un archivo, no se cambia nada: antes de hacerlo se comprueba que el error
# siga ahi.

# Tablas de un tema que en los datos abiertos faltan o solo traen el encabezado, y que se
# leen de los microdatos. Son tres del censo de derechos humanos estatal de 2017 y cinco del
# CNGSPSPE: cuatro de 2018, que no estan, y tratasex, de 2019, que viene sin filas. Los zip en
# CSV si traen su diccionario y sus catalogos. En 2018, en el lugar de actexclu y de aregesdo
# hay tablas de otros temas (partcopl y aregesco), que se devuelven tambien.
gobierno_solo_dbf <- function(programa, year, base) {
  switch(
    paste(programa, year, base),
    "cndhe 2017 estruc_organizacional" = "desccons",
    "cndhe 2017 recursos_presupuestal" = "presfunc",
    "cndhe 2017 funciones_especificas" = "infoesta",
    "cngspspe 2018 estructura_rechuma" = "datoinst",
    "cngspspe 2018 tramite_serv" = "tramifre",
    "cngspspe 2018 recursos_mater" = "actexclu",
    "cngspspe 2018 sist_arch_doc_elec" = "aregesdo",
    "cngspspe 2019 adolesce_trata_ext" = "tratasex",
    character()
  )
}

# Catalogos de un tema del CNGSPSPE que se leen de los microdatos, porque el de los datos
# abiertos falta (tres), viene vacio (cuatro) o es de otro tema o de otra version (ocho). En las
# tablas de esos temas, las claves que hay en los datos son las que describe el de los
# microdatos. Por ejemplo, el de los temas de capacitacion en transparencia de 2015 trae los de
# proteccion civil.
gobierno_catalogos_dbf <- function(programa, year, base) {
  switch(
    paste(programa, year, base),
    "cngspspe 2012 ap_estructura_org" = "funcion",
    "cngspspe 2012 ap_recursos" = "funcion",
    "cngspspe 2012 jc_justicia_recursos" = c("niv_esco", "ran_ingr"),
    "cngspspe 2015 transparencia" = "temas",
    "cngspspe 2015 infraest_recursos_pob_reclusa" = "estructu",
    "cngspspe 2015 personal_seg_pub" = "estructu",
    "cngspspe 2016 proteccion_civil" = "temas",
    "cngspspe 2016 padron_catastral" = "tip_usos",
    "cngspspe 2016 ejercicio_funcion" = "ubic_geo",
    "cngspspe 2016 infraestructura_seg_pub" = "ubic_geo",
    "cngspspe 2016 mando_unico_pol" = "ubic_geo",
    "cngspspe 2016 adolescentes_en_tratamiento" = "tipo_ing",
    "cngspspe 2017 defensoria_pubofic" = "tipomate",
    "cngspspe 2018 infraestruc_segpub" = "ubic_geo",
    character()
  )
}

# Archivo de microdatos (DBF) del tema elegido: el que tiene su mismo nombre corto. Los
# archivos de los dos formatos se llaman igual, salvo por las mayusculas y por el prefijo
# "conjunto_de_datos_", que llevan algunos CSV.
gobierno_tema_dbf <- function(programa, elegido) {
  temas <- gobierno_temas(programa, elegido$year, dbf = TRUE)
  temas[temas$modulo == elegido$modulo & temas$base == elegido$base, ]
}

# TRUE si una tabla es de las que el INEGI publico con cada fila dos veces en los datos
# abiertos: 60 de las 61 de planeacion y gestion territorial de 2018 (todas menos trazomi) y
# spinfrae, de seguridad publica de 2014, en el CNGSPSPE; y esta_geo, de 2015, en el censo
# municipal, que hasta la version 2.0.0 se devolvia asi.
gobierno_viene_doble <- function(programa, year, modulo, tabla) {
  switch(
    paste(programa, year, modulo),
    "cngmd 2015 administracion" = tabla == "esta_geo",
    "cngspspe 2014 seguridad" = tabla == "spinfrae",
    "cngspspe 2018 territorio" = TRUE,
    FALSE
  )
}

# Una de las dos copias de cada fila. Solo cambia la tabla si todas sus filas estan un numero
# par de veces: si no, no viene doble. De dos filas iguales que si son dos quedan las dos, y
# todas, en el orden en que aparecen.
gobierno_sin_copias <- function(datos) {
  if (nrow(datos) == 0) {
    return(datos)
  }
  filas <- do.call(paste, c(unname(as.list(datos)), sep = "\001"))
  cual <- match(filas, unique(filas))
  copias <- tabulate(cual)
  if (any(copias %% 2 != 0)) {
    return(datos)
  }
  vez <- stats::ave(seq_along(cual), cual, FUN = seq_along)
  datos <- datos[vez <= copias[cual] / 2, , drop = FALSE]
  rownames(datos) <- NULL
  datos
}

# En ejer_fnc, de seguridad publica de 2012 del CNGSPSPE, los nombres de dos columnas estan
# intercambiados: TT_VICTI trae los presuntos delitos y TT_PREDE, las victimas. Lo dicen los
# microdatos, iguales en sus 17,242 filas con los nombres en su lugar, y las preguntas: en las
# filas de presuntos delitos (ESTRUCTU 207 y 209), la columna con datos tiene que ser TT_PREDE.
# Devuelve la tabla con los nombres en su lugar, o la misma si ya lo estan.
gobierno_nombres_cambiados <- function(datos, programa, year, modulo, tabla) {
  if (!identical(paste(programa, year, modulo, tabla), "cngspspe 2012 seguridad ejer_fnc")) {
    return(datos)
  }
  lugar <- match(c("tt_victi", "tt_prede", "estructu"), tolower(names(datos)))
  if (anyNA(lugar)) {
    return(datos)
  }
  de_delitos <- datos[[lugar[3]]] %in% c("207", "209")
  if (all(is.na(datos[[lugar[2]]][de_delitos])) && any(!is.na(datos[[lugar[1]]][de_delitos]))) {
    names(datos)[lugar[1:2]] <- names(datos)[lugar[2:1]]
  }
  datos
}

# Aviso de las tablas que se corrigieron: `dobles` son las que venian con cada fila dos veces
# y `cambiadas`, las que tenian los nombres intercambiados.
gobierno_avisar_errores <- function(programa, year, dobles, cambiadas) {
  if (length(dobles) > 0) {
    message(
      "En los datos abiertos de ", year, ", el INEGI repite cada fila de ", enumerar_y(dobles), ". ", programa,
      "() la devuelve una sola vez, como en los microdatos de la misma edici\u00f3n."
    )
  }
  if (length(cambiadas) > 0) {
    message(
      "En los datos abiertos de ", year, ", los nombres TT_VICTI y TT_PREDE de la tabla ", enumerar_y(cambiadas),
      " est\u00e1n intercambiados. ", programa, "() los pone en su lugar."
    )
  }
  invisible()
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
  con_fuente <- function(resultado, fuente = elegido$url) {
    attr(resultado, "fuente") <- fuente
    resultado
  }
  # Los DBF de agua y de residuos de 2011 traen letras con acento danadas
  acentos <- identical(programa, "cngmd") && year == 2011 && modulo %in% c("agua", "residuos")
  leer <- function(archivo, tabla, formato = elegido$formato) {
    gobierno_leer_cruda(archivo, formato, tabla, acentos = acentos)
  }
  leer_nombre <- function(nombre) {
    leer(extraer(datos[match(nombre, datos$tabla), ]), nombre)
  }
  preparar <- function(cruda, tabla, catalogo = FALSE) {
    coma <- paste(programa, year, elegido$archivo, tabla, sep = "/") %in% gobierno_tablas_coma()
    nombres_mayusculas(
      gobierno_preparar(cruda, programa, modulo, coma = coma, catalogo = catalogo, year = year)
    )
  }
  # Archivo, formato y direccion de las tablas o de los catalogos (`tipo`) que se leen de los
  # microdatos del tema
  de_microdatos <- function(nombres, tipo) {
    microdatos <- gobierno_tema_dbf(programa, elegido)
    zip_dbf <- descargar(microdatos)
    filas <- gobierno_contenido(zip_dbf, "dbf", programa)
    filas <- filas[filas$tipo == tipo & filas$tabla %in% nombres, ]
    faltan <- setdiff(nombres, filas$tabla)
    if (length(faltan) > 0) {
      detener(
        if (tipo == "datos") "La tabla " else "El cat\u00e1logo ", enumerar(faltan), " no est\u00e1 en ",
        basename(microdatos$url), "."
      )
    }
    filas$archivo <- extraer(filas, zip_dbf)
    filas$formato <- rep("dbf", nrow(filas))
    filas$url <- rep(microdatos$url, nrow(filas))
    filas
  }
  # Los que se leen del zip del tema
  del_tema <- function(filas) {
    filas$archivo <- extraer(filas)
    filas$formato <- rep(elegido$formato, nrow(filas))
    filas$url <- rep(elegido$url, nrow(filas))
    filas
  }

  if (identical(tabla, "catalogos")) {
    solo_dbf <- gobierno_catalogos_dbf(programa, year, elegido$base)
    filas <- del_tema(contenido[contenido$tipo == "catalogo" & !contenido$tabla %in% solo_dbf, ])
    if (length(solo_dbf) > 0) {
      filas <- rbind(filas, de_microdatos(solo_dbf, "catalogo"))
    }
    filas <- filas[gobierno_orden_natural(filas$tabla), ]
    if (nrow(filas) == 0) {
      detener("El archivo del tema ", etiqueta, " no incluye cat\u00e1logos.")
    }
    catalogos <- lapply(seq_len(nrow(filas)), function(i) {
      preparar(leer(filas$archivo[i], filas$tabla[i], filas$formato[i]), filas$tabla[i], catalogo = TRUE)
    })
    names(catalogos) <- filas$tabla
    return(con_fuente(catalogos, unique(c(elegido$url, filas$url))))
  }

  # Tablas que solo estan en los microdatos: las que faltan en el zip o vienen sin filas
  solo_dbf <- Filter(function(nombre) {
    !nombre %in% datos$tabla || nrow(leer_nombre(nombre)) == 0
  }, gobierno_solo_dbf(programa, year, elegido$base))
  datos <- datos[!datos$tabla %in% solo_dbf, ]
  if (nrow(datos) == 0 && length(solo_dbf) == 0) {
    detener(
      "El archivo del tema ", etiqueta, " no contiene tablas en formato ", elegido$formato,
      ". Contiene: ", enumerar(basename(contenido$ruta[contenido$tipo != "carpeta"]), maximo = 15), "."
    )
  }

  # Listas de municipios, que se unen. Si todas las tablas pedidas estan en el tema, basta
  # con unir las suyas
  listas <- Filter(function(lista) all(lista$partes %in% datos$tabla), gobierno_listas(programa, year))
  conocidas <- c(datos$tabla, solo_dbf, unlist(lapply(listas, function(lista) lista$nombre)))
  pedidas <- if (all(tabla %in% conocidas)) tabla
  unidas <- gobierno_unir_listas(programa, year, datos$tabla, leer_nombre, pedidas)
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
  lugares <- del_tema(datos[match(setdiff(nombres, c(names(unidas), solo_dbf)), datos$tabla), ])
  if (any(solo_dbf %in% nombres)) {
    lugares <- rbind(lugares, de_microdatos(intersect(solo_dbf, nombres), "datos"))
  }

  sin_clave <- character()
  # Lo que hay que avisar de cada tabla
  varias <- character()
  dobles <- character()
  cambiadas <- character()
  desglose <- list()
  ejemplos <- list()
  tablas <- lapply(nombres, function(nombre) {
    lugar <- lugares[match(nombre, lugares$tabla), ]
    cruda <- if (nombre %in% names(unidas)) {
      unidas[[nombre]]$datos
    } else {
      leer(lugar$archivo, nombre, lugar$formato)
    }
    if (gobierno_viene_doble(programa, year, modulo, nombre)) {
      filas <- nrow(cruda)
      cruda <- gobierno_sin_copias(cruda)
      if (nrow(cruda) < filas) {
        dobles <<- c(dobles, nombre)
      }
    }
    antes <- names(cruda)
    cruda <- gobierno_nombres_cambiados(cruda, programa, year, modulo, nombre)
    if (!identical(names(cruda), antes)) {
      cambiadas <<- c(cambiadas, nombre)
    }
    leida <- preparar(cruda, nombre)
    pregunta <- gobierno_columna_pregunta(programa, year, nombre)
    if (gobierno_varias_preguntas(leida, pregunta)) {
      varias[nombre] <<- pregunta
    }
    if (gobierno_con_desglose(programa, year)) {
      geograficas <- unlist(gobierno_columnas_clave(leida, programa, modulo, year), use.names = FALSE)
      columnas <- gobierno_columnas_desglose(leida, geograficas)
      if (length(columnas) > 0) {
        desglose[[nombre]] <<- columnas
        for (columna in names(columnas)) {
          bloque <- as.character(columnas[[columna]])
          ejemplos[[bloque]] <<- ejemplos[[bloque]] %||% leida[[columna]]
        }
      }
    }
    if (!is.null(entidades)) {
      filtrada <- gobierno_filtrar_entidades(leida, entidades, programa, modulo, year)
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
  gobierno_avisar_errores(programa, year, dobles, cambiadas)
  catalogos <- c(contenido$tabla[contenido$tipo == "catalogo"], gobierno_catalogos_dbf(programa, year, elegido$base))
  gobierno_avisar_preguntas(names(varias), year, catalogos, unname(varias))
  gobierno_avisar_desglose(desglose, ejemplos)
  if (identical(programa, "cngf") && modulo == "programas_sociales") {
    gobierno_avisar_ceros(tablas)
  }
  if (identical(programa, "cngf") && modulo %in% c("administracion", "empresas")) {
    # Los catalogos de las columnas de esas tablas. Si no se pueden leer, no hay aviso, pero las
    # tablas se devuelven
    columnas <- tolower(unique(unlist(lapply(tablas, names), use.names = FALSE)))
    filas <- contenido[contenido$tipo == "catalogo" & contenido$tabla %in% columnas, ]
    descritas <- tryCatch(
      stats::setNames(lapply(extraer(filas), gobierno_leer_tabla, elegido$formato, programa, catalogo = TRUE), filas$tabla),
      error = function(e) list()
    )
    gobierno_avisar_consolidados(lapply(tablas, gobierno_consolidados, catalogos = descritas))
  }
  if (!is.null(tabla) && length(tabla) == 1) {
    return(tablas[[1]])
  }
  indice <- indice_del_tema()
  indice <- indice[match(nombres, indice$TABLA), ]
  rownames(indice) <- NULL
  attr(tablas, "indice") <- indice
  con_fuente(tablas, unique(c(elegido$url, lugares$url)))
}
