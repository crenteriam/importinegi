# Utilidades internas: lectura de tablas ---------------------------------------

# Lee una tabla del INEGI segun la extension del archivo (dbf, csv o xlsx).
#
# faltantes  Codigos que el INEGI usa para datos no disponibles o reservados
#            (por ejemplo "*" y "N/D"); se convierten en NA.
# convertir  TRUE para convertir a numero las columnas de texto que solo
#            contienen numeros.
# texto      Columnas que siempre deben quedar como texto aunque parezcan
#            numeros (por ejemplo las claves geograficas).
leer_tabla <- function(archivo, faltantes = NULL, convertir = FALSE, texto = NULL) {
  extension <- tolower(tools::file_ext(archivo))
  datos <- switch(
    extension,
    dbf = leer_dbf(archivo),
    csv = leer_csv(archivo),
    xlsx = leer_xlsx(archivo),
    detener(
      "No se puede leer ", basename(archivo), ": el formato \"", extension,
      "\" no est\u00e1 soportado. Formatos disponibles: \"dbf\", \"csv\", \"xlsx\"."
    )
  )
  if (!is.null(faltantes)) {
    datos <- limpiar_faltantes(datos, faltantes)
  }
  if (convertir) {
    datos <- convertir_numericas(datos, texto = texto)
  }
  datos
}

# Lee un DBF y deja su texto en UTF-8 (texto_ordenar()). La pagina de codigos que
# declara el encabezado del archivo solo desempata: algunos DBF del INEGI
# declaran una y estan en otra. Con `mezclado`, para los temas de agua y de
# residuos de cngmd() de 2011, el texto se repara palabra por palabra
# (reparar_acentos()), porque paso por varias conversiones distintas.
#
# Omite los registros que el archivo marca como borrados: foreign::read.dbf()
# no revisa esa marca y los devuelve como si fueran vigentes.
#
# Quita las columnas que no son datos (dbf_quitar_sobrantes()): las que
# foreign::read.dbf() lee de mas en los DBF con espacio reservado en el
# encabezado y las internas de Visual FoxPro.
#
# Los nombres de campo que no son ASCII tambien quedan en UTF-8. Con ellos,
# foreign::read.dbf() se detiene en una sesion en UTF-8 ("invalid multibyte
# string") y, en una que no lo es, cambia la letra por un punto: el resultado
# dependeria del equipo. Se le da a leer una copia temporal con esos nombres en
# ASCII (dbf_copia_ascii()) y despues se ponen los del archivo.
leer_dbf <- function(archivo, mezclado = FALSE) {
  declarada <- dbf_codificacion(archivo)
  ajenos <- dbf_nombres_no_ascii(archivo)
  legible <- archivo
  if (nrow(ajenos) > 0) {
    legible <- dbf_copia_ascii(archivo, ajenos$campo)
    on.exit(unlink(legible), add = TRUE)
  }
  mensajes <- list()
  datos <- withCallingHandlers(
    foreign::read.dbf(legible, as.is = TRUE),
    message = function(m) {
      mensajes[[length(mensajes) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  names(datos)[ajenos$campo] <- ajenos$nombre
  # foreign::read.dbf() numera las filas con texto ("1", "2"...), que ocupa
  # 61 MB por millon de filas: se deja la numeracion automatica
  rownames(datos) <- NULL
  datos <- dbf_quitar_sobrantes(datos, archivo, mensajes)
  borrados <- dbf_borrados(archivo)
  if (any(borrados)) {
    marcas <- c(borrados, rep(FALSE, max(0, nrow(datos) - length(borrados))))
    datos <- datos[!marcas[seq_len(nrow(datos))], , drop = FALSE]
    rownames(datos) <- NULL
  }
  datos <- if (mezclado) reparar_acentos_dbf(datos, declarada) else texto_ordenar(datos, declarada = declarada)
  nulos_a_na(datos)
}

# Capa que lee `lectura` (una llamada a sf::st_read()), sin los registros que su DBF
# marca como borrados, como en leer_dbf(), y sin lo que sf escribe entonces en la
# consola. Si hay alguno, sf lee la capa dos veces y lo dice en ingles, aunque se le
# pida quiet = TRUE ("Re-reading with feature count reset from 27391 to 27389"): es
# texto y no un mensaje de R, asi que suppressMessages() no lo calla. Las versiones de
# sf anteriores a la 1.0-15 no avisan ni los quitan: por cada uno dejan una fila vacia
# al final de la capa.
capa_sin_borrados <- function(lectura, dbf) {
  utils::capture.output(datos <- lectura)
  if (utils::packageVersion("sf") < "1.0.15" && file.exists(dbf)) {
    borrados <- dbf_borrados(dbf)
    if (any(borrados) && nrow(datos) == length(borrados)) {
      datos <- datos[seq_len(sum(!borrados)), ]
    }
  }
  datos
}

# Registros de un DBF marcados como borrados: un valor logico por registro. El
# primer byte de cada registro es un espacio si el registro esta vigente y un
# asterisco si se borro. El INEGI publica algunos archivos con registros
# borrados (por ejemplo, dos en las erogaciones de la ENIGH 2006) y no los
# cuenta en su documentacion. El archivo se recorre por bloques para no cargarlo
# completo en memoria.
dbf_borrados <- function(archivo) {
  conexion <- file(archivo, open = "rb")
  on.exit(close(conexion))
  encabezado <- readBin(conexion, what = "raw", n = 12)
  if (length(encabezado) < 12) {
    return(logical())
  }
  entero <- function(bytes) sum(as.numeric(bytes) * 256^(seq_along(bytes) - 1))
  registros <- entero(encabezado[5:8])
  largo_encabezado <- entero(encabezado[9:10])
  largo_registro <- entero(encabezado[11:12])
  if (registros == 0 || largo_registro == 0 || largo_encabezado < 12) {
    return(logical())
  }
  # El resto del encabezado se lee para avanzar hasta el primer registro
  readBin(conexion, what = "raw", n = largo_encabezado - 12)
  por_bloque <- max(1, floor(8 * 1024^2 / largo_registro))
  marcas <- vector("list", ceiling(registros / por_bloque))
  leidos <- 0
  bloque <- 0
  while (leidos < registros) {
    pedidos <- min(por_bloque, registros - leidos)
    bytes <- readBin(conexion, what = "raw", n = pedidos * largo_registro)
    completos <- length(bytes) %/% largo_registro
    if (completos == 0) {
      break
    }
    bloque <- bloque + 1
    marcas[[bloque]] <- bytes[seq.int(1, by = largo_registro, length.out = completos)] == as.raw(0x2a)
    leidos <- leidos + completos
    if (completos < pedidos) {
      break
    }
  }
  if (bloque == 0) logical() else unlist(marcas[seq_len(bloque)], use.names = FALSE)
}

# Numero de campos que declara un DBF: los descriptores de 32 bytes que hay
# desde el byte 33 hasta la marca 0x0D que cierra la lista. NA si el
# encabezado no se puede leer.
dbf_campos <- function(archivo) {
  inicio <- readBin(archivo, what = "raw", n = 12)
  if (length(inicio) < 12) {
    return(NA_integer_)
  }
  largo <- sum(as.numeric(inicio[9:10]) * c(1, 256))
  encabezado <- readBin(archivo, what = "raw", n = largo)
  if (largo < 33 || length(encabezado) < largo) {
    return(NA_integer_)
  }
  fin <- which(encabezado[seq.int(33, largo, by = 32)] == as.raw(0x0d))
  if (length(fin) == 0) NA_integer_ else fin[1] - 1L
}

# Posicion de las columnas internas de Visual FoxPro, que en el encabezado son de
# tipo "0": _NullFlags marca con bits que celdas de cada registro son nulas. No son
# datos, el INEGI no las documenta y las celdas nulas ya vienen en blanco. Las
# tienen 27 de los 50 archivos de la ENDUTIH de 2015 a 2025.
dbf_internas <- function(archivo) {
  campos <- dbf_campos(archivo)
  if (is.na(campos) || campos == 0) {
    return(integer())
  }
  # Cada campo se describe en 32 bytes, despues de los 32 del archivo: el 12 es su tipo
  encabezado <- readBin(archivo, what = "raw", n = 32 * (campos + 1))
  which(encabezado[32 * seq_len(campos) + 12] == charToRaw("0"))
}

# Bytes de los nombres de los campos de un DBF, sin el relleno: una lista con
# un vector por campo. El nombre ocupa los primeros 11 bytes del descriptor de
# cada campo y termina en un byte nulo.
dbf_nombres <- function(archivo) {
  campos <- dbf_campos(archivo)
  if (is.na(campos) || campos == 0) {
    return(list())
  }
  encabezado <- readBin(archivo, what = "raw", n = 32 * (campos + 1))
  lapply(seq_len(campos), function(campo) {
    nombre <- encabezado[32 * campo + 1:11]
    nombre[cumsum(nombre == as.raw(0)) == 0]
  })
}

# Campos de un DBF cuyo nombre no es ASCII: su posicion y su nombre como esta en
# el archivo, sin convertir (de eso se encarga texto_ordenar()). Hasta hoy solo
# los tiene la tabla de hogares de la ENUT 2002 (TAMAÑO_LOC y TAMAÑO).
dbf_nombres_no_ascii <- function(archivo) {
  nombres <- dbf_nombres(archivo)
  campo <- which(vapply(nombres, function(nombre) any(nombre > as.raw(0x7f)), logical(1)))
  data.frame(
    campo = campo,
    nombre = vapply(nombres[campo], rawToChar, character(1)),
    stringsAsFactors = FALSE
  )
}

# Copia temporal de un DBF con los nombres de los campos indicados en ASCII:
# cada byte que no lo es se cambia por una "x" minuscula, que ningun nombre del
# INEGI usa. Los datos no cambian.
dbf_copia_ascii <- function(archivo, campos) {
  bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
  for (campo in campos) {
    lugar <- 32 * campo + 1:11
    lugar <- lugar[bytes[lugar] > as.raw(0x7f)]
    bytes[lugar] <- charToRaw("x")
  }
  copia <- tempfile("importinegi_", fileext = ".dbf")
  writeBin(bytes, copia)
  copia
}

# Quita de una tabla leida con foreign::read.dbf() las columnas que no son datos:
#
# - Las internas de Visual FoxPro (dbf_internas()).
# - Las que foreign lee de mas. Los DBF que escribe Visual FoxPro reservan 263
#   bytes en el encabezado despues de la lista de campos; foreign calcula el
#   numero de campos con el largo del encabezado y lee ese espacio como ocho
#   campos sin nombre ni datos, a los que llama "X.", "X", "X.1"... (el ITER del
#   Censo 2010 y el del Conteo 2005). Se quitan las columnas que siguen al ultimo
#   campo que declara el archivo, solo si todas tienen uno de esos nombres y
#   ningun valor.
#
# foreign anuncia en ingles el nombre que les pone a unas y a otras (llama
# X_NullFlags a _NullFlags): se callan esos mensajes y los demas de la lectura
# (`mensajes`) se vuelven a emitir.
dbf_quitar_sobrantes <- function(datos, archivo, mensajes) {
  campos <- dbf_campos(archivo)
  sobrantes <- dbf_internas(archivo)
  if (!is.na(campos) && campos > 0 && campos < ncol(datos)) {
    extra <- datos[-seq_len(campos)]
    vacias <- vapply(extra, function(valores) {
      all(is.na(valores) | (is.character(valores) & !nzchar(trimws(valores))))
    }, logical(1))
    if (all(grepl("^X(\\.+[0-9]*)*$", names(extra))) && all(vacias)) {
      sobrantes <- c(sobrantes, seq.int(campos + 1, ncol(datos)))
    }
  }
  for (mensaje in mensajes) {
    texto <- sub("\\s+$", "", conditionMessage(mensaje))
    if (!any(endsWith(texto, sQuote(names(datos)[sobrantes])))) {
      message(mensaje)
    }
  }
  if (length(sobrantes) == 0) {
    return(datos)
  }
  tipos <- attr(datos, "data_types")
  datos <- datos[-sobrantes]
  attr(datos, "data_types") <- tipos[-sobrantes]
  datos
}

# Cambia por punto la coma decimal de los campos numericos de un DBF. El formato
# pide punto, y GDAL deja de leer un numero en la coma: "171213,53" llega como
# 171213, y "2,08E+011", como 2. Se revisan los primeros registros y solo si hay
# comas se corrige el archivo, que debe ser una copia propia; la coma y el punto
# ocupan lo mismo. Los campos de texto no cambian. Devuelve TRUE si lo corrigio.
dbf_coma_decimal <- function(archivo, registros = 200) {
  campos <- dbf_campos(archivo)
  if (is.na(campos) || campos == 0) {
    return(invisible(FALSE))
  }
  inicio <- readBin(archivo, what = "raw", n = 12)
  entero <- function(bytes) sum(as.numeric(bytes) * 256^(seq_along(bytes) - 1))
  largo_encabezado <- entero(inicio[9:10])
  largo_registro <- entero(inicio[11:12])
  # Cada campo se describe en 32 bytes: el 12 es su tipo y el 17, su ancho
  encabezado <- readBin(archivo, what = "raw", n = largo_encabezado)
  descriptor <- function(byte) encabezado[32 * seq_len(campos) + byte]
  numericos <- which(descriptor(12) %in% charToRaw("NF"))
  anchos <- as.integer(descriptor(17))
  if (length(numericos) == 0 || largo_registro == 0) {
    return(invisible(FALSE))
  }
  # El primer byte de un registro es la marca de borrado
  inicios <- 2 + cumsum(c(0, anchos[-campos]))
  posiciones <- unlist(lapply(numericos, function(campo) inicios[campo] + seq_len(anchos[campo]) - 1))
  comas <- function(bytes) {
    donde <- which(bytes == as.raw(0x2c))
    donde <- donde[donde > largo_encabezado]
    en_registro <- (donde - largo_encabezado - 1) %% largo_registro + 1
    donde[en_registro %in% posiciones]
  }
  if (length(comas(readBin(archivo, what = "raw", n = largo_encabezado + registros * largo_registro))) == 0) {
    return(invisible(FALSE))
  }
  bytes <- readBin(archivo, what = "raw", n = file.size(archivo))
  bytes[comas(bytes)] <- as.raw(0x2e)
  writeBin(bytes, archivo)
  invisible(TRUE)
}

# Pagina de codigos que declara un DBF en el byte 29 de su encabezado, o NA.
dbf_codificacion <- function(archivo) {
  encabezado <- readBin(archivo, what = "raw", n = 32)
  if (length(encabezado) < 30) {
    return(NA_character_)
  }
  switch(
    sprintf("%02x", as.integer(encabezado[30])),
    "01" = "CP437",
    "02" = "CP850",
    "03" = "CP1252",
    "57" = "CP1252",
    NA_character_
  )
}

# Lee un CSV con todas sus columnas como texto. El INEGI publica sus CSV en
# UTF-8 (a veces con BOM) y algunos en otra codificacion, o en dos a la vez. Se
# lee como si estuviera en UTF-8, que no cambia ningun byte, y texto_ordenar()
# decide despues con el contenido.
#
# Algunos CSV de pocas filas no terminan con un salto de linea (por ejemplo, las
# tablas de una sola fila del censo de derechos humanos federal de 2017 a
# 2019). read.csv() los lee completos, pero avisa ("incomplete final line found
# by readTableHeader"); ese aviso se omite porque no hay nada que corregir. Se
# reconoce por el nombre de la funcion, que no cambia con el idioma de R.
#
# `separador` es el de las columnas: alguna tabla con extension .csv viene separada
# con tabuladores (ver gobierno_leer_csv()).
leer_csv <- function(archivo, separador = ",") {
  datos <- withCallingHandlers(
    utils::read.csv(
      archivo,
      sep = separador,
      colClasses = "character",
      encoding = "UTF-8",
      check.names = FALSE,
      na.strings = "",
      strip.white = !espacio_duro_es_espacio(),
      stringsAsFactors = FALSE
    ),
    warning = function(aviso) {
      if (grepl("readTableHeader", conditionMessage(aviso), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  # La marca de UTF-8 (BOM) queda pegada al nombre de la primera columna, salvo en
  # una sesion en UTF-8, y la quita texto_ordenar()
  nulos_a_na(texto_ordenar(datos))
}

# En una sesion en Latin-1 (Windows con R 4.1), read.csv() recorta tambien el
# byte 0xA0 al principio de una celda, porque ahi es el espacio duro. En un
# archivo en la pagina de DOS ese byte es la a con acento, y se perderia. En esas
# sesiones los espacios los recorta texto_ordenar(), despues de leer.
espacio_duro_es_espacio <- function() {
  isTRUE(l10n_info()[["Latin-1"]])
}

# Lee un archivo XLSX del INEGI con el paquete readxl (opcional). Los XLSX
# pueden traer filas de titulo antes del encabezado y notas al pie: en cada
# hoja se busca la fila de encabezado (la primera que contiene la clave de la
# entidad, como CVE_ENT, o la clave integrada CVEGEO) y se conservan solo las
# filas con una clave de entidad numerica. Todo se lee como texto, como los CSV
# y los DBF; despues se convierten las columnas numericas. Si varias hojas
# tienen datos, se combinan.
leer_xlsx <- function(archivo) {
  requiere_paquete("readxl")
  claves <- c(claves_geograficas()$ent$nombres, "CVEGEO")
  tablas <- list()
  for (hoja in readxl::excel_sheets(archivo)) {
    vista <- readxl::read_excel(
      archivo, sheet = hoja, col_names = FALSE, col_types = "text", n_max = 30, .name_repair = "minimal"
    )
    if (nrow(vista) == 0) {
      next
    }
    encabezado <- which(apply(as.matrix(vista), 1, function(fila) any(toupper(trimws(fila)) %in% claves)))
    if (length(encabezado) == 0) {
      next
    }
    datos <- readxl::read_excel(
      archivo, sheet = hoja, skip = encabezado[1] - 1, col_types = "text", .name_repair = "minimal"
    )
    datos <- as.data.frame(datos, stringsAsFactors = FALSE)
    names(datos) <- trimws(names(datos))
    vacias <- (is.na(names(datos)) | !nzchar(names(datos))) & vapply(datos, function(x) all(is.na(x)), logical(1))
    datos <- datos[, !vacias, drop = FALSE]
    entidad <- columna_clave(datos, "ent")
    if (!is.na(entidad)) {
      datos <- datos[!is.na(datos[[entidad]]) & grepl("^[0-9]+$", trimws(datos[[entidad]])), , drop = FALSE]
    }
    rownames(datos) <- NULL
    tablas[[length(tablas) + 1]] <- datos
  }
  if (length(tablas) == 0) {
    detener(
      "No se encontr\u00f3 una tabla de datos en ", basename(archivo), ": ninguna hoja tiene una columna ",
      "con la clave de la entidad. Es posible que el INEGI haya cambiado el archivo; puedes reportarlo en ",
      "https://github.com/crenteriam/importinegi/issues"
    )
  }
  nulos_a_na(texto_ordenar(combinar_tablas(tablas)))
}

# Lee una hoja de un XLSX como una matriz de textos, donde el renglon y la columna son los de Excel. Es para
# los tabulados que se leen por posicion: ena() y enaproce(). `hoja` es su nombre o su lugar en el archivo.
leer_hoja_xlsx <- function(archivo, hoja = 1L) {
  celdas <- as.data.frame(suppressMessages(readxl::read_excel(
    archivo, sheet = hoja, range = readxl::cell_limits(c(1, 1), c(NA, NA)), col_names = FALSE, col_types = "text",
    .name_repair = "minimal"
  )), stringsAsFactors = FALSE)
  names(celdas) <- paste0("V", seq_along(celdas))
  celdas <- as.matrix(texto_ordenar(celdas))
  dimnames(celdas) <- NULL
  celdas
}

# Convierte en NA el texto "NULL", escrito con mayusculas o con minusculas
# ("NULL", "Null", "null"). Algunos archivos del INEGI traen "NULL" en las
# celdas que no tenian valor en la base de datos de origen: los diccionarios de
# los censos de gobierno lo listan entre los valores validos de las columnas,
# sin definirlo. La regla es del paquete, no de un proyecto: la aplican
# leer_dbf(), leer_csv() y leer_xlsx(), y las funciones que todavia leen sus
# archivos por su cuenta la aplican a su resultado.
#
# Solo cuenta la celda completa: un texto que contiene la palabra no cambia.
# Para no recorrer dos veces las tablas grandes, primero se buscan las celdas
# que contienen "null" (pocas o ninguna) y solo en ellas se comprueba que no
# tengan nada mas que espacios alrededor. Tambien revisa los factores; no toca
# las columnas de otro tipo (numeros, fechas, geometrias).
#
# `marcas` son los textos que se convierten, con la misma comparacion. Por
# omision, solo "NULL". sig_mg() y sig_rnc() la usan tambien con las marcas de
# marcas_no_aplica().
nulos_a_na <- function(datos, marcas = "NULL") {
  marcas <- toupper(marcas)
  # Las marcas, como texto literal en una expresion regular
  patron <- paste(gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", marcas), collapse = "|")
  for (columna in seq_along(datos)) {
    valores <- datos[[columna]]
    if (is.factor(valores)) {
      nulos <- toupper(trimws(levels(valores))) %in% marcas
      if (any(nulos)) {
        levels(valores)[nulos] <- NA
        datos[[columna]] <- valores
      }
    } else if (is.character(valores)) {
      candidatos <- which(grepl(patron, valores, ignore.case = TRUE, perl = TRUE, useBytes = TRUE))
      nulos <- candidatos[toupper(trimws(valores[candidatos])) %in% marcas]
      if (length(nulos) > 0) {
        valores[nulos] <- NA_character_
        datos[[columna]] <- valores
      }
    }
  }
  datos
}

# Marcas con las que el INEGI escribe que un dato no aplica, con siglas o con
# palabras. sig_mg() y sig_rnc() las convierten en NA; nulos_a_na() las compara
# sin distinguir mayusculas. En esas dos funciones, "N/D" y "No disponible"
# (dato no disponible) y "Ninguno" se conservan como texto (decision del
# autor, 5-dic).
marcas_no_aplica <- function() {
  c("N/A", "NO APLICA")
}

# Convierte en NA los codigos de dato faltante de las columnas de texto, salvo
# en las columnas indicadas en `excepto`.
limpiar_faltantes <- function(datos, codigos = c("*", "N/D"), excepto = NULL) {
  for (columna in setdiff(names(datos), excepto)) {
    valores <- datos[[columna]]
    if (is.character(valores)) {
      valores[trimws(valores) %in% codigos] <- NA_character_
      datos[[columna]] <- valores
    }
  }
  datos
}

# Convierte a numero las columnas de texto cuyos valores son todos numericos.
# Por omision no convierte las columnas con ceros a la izquierda ("09",
# "0001"), porque suelen ser claves; con `ceros = TRUE` tambien las convierte.
# Nunca convierte las columnas indicadas en `texto`.
convertir_numericas <- function(datos, texto = NULL, ceros = FALSE) {
  aplicar_conversion(datos, decidir_conversion(list(datos), texto = texto, ceros = ceros))
}

# Perfil de una columna de texto: cuantos valores tiene, si todos son numeros
# y, en ese caso, si alguno tiene ceros a la izquierda o decimales y el mayor
# valor absoluto de los que podrian no caber en un entero (los de 10 o mas
# caracteres; los demas son menores que mil millones). Tambien son numeros los
# que no tienen parte entera (".5") y los que terminan en punto ("1176000."),
# que algunos archivos de los censos de gobierno escriben asi.
perfil_numerico <- function(valores) {
  presentes <- trimws(valores[!is.na(valores)])
  numero <- all(grepl("^-?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)$", presentes))
  if (!numero) {
    return(list(n = length(presentes), numero = FALSE, clave = FALSE, punto = FALSE, maximo = 0))
  }
  punto <- any(grepl(".", presentes, fixed = TRUE))
  largos <- if (punto) character() else presentes[nchar(presentes) >= 10]
  list(
    n = length(presentes),
    numero = TRUE,
    clave = any(grepl("^-?0[0-9]", presentes)),
    punto = punto,
    maximo = if (length(largos) > 0) max(abs(as.numeric(largos))) else 0
  )
}

# Decide que columnas de texto se convierten a numero ("entero" o "real") con
# los valores de una o varias tablas con las mismas columnas. Una columna se
# convierte si es texto en todas las tablas y todos sus valores son numeros;
# las que tienen ceros a la izquierda solo se convierten con `ceros = TRUE` o
# si estan en `medidas`. Nunca se convierten las columnas de `texto`.
decidir_conversion <- function(tablas, texto = NULL, ceros = FALSE, medidas = character()) {
  protegidas <- tolower(texto %||% character())
  medidas <- tolower(medidas)
  decision <- character()
  for (columna in names(tablas[[1]])) {
    if (tolower(columna) %in% protegidas) {
      next
    }
    valores <- lapply(tablas, function(tabla) tabla[[columna]])
    if (!all(vapply(valores, is.character, logical(1)))) {
      next
    }
    perfiles <- lapply(valores, perfil_numerico)
    dato <- function(campo, tipo) vapply(perfiles, function(perfil) perfil[[campo]], tipo)
    if (sum(dato("n", numeric(1))) == 0 || !all(dato("numero", logical(1)))) {
      next
    }
    if (any(dato("clave", logical(1))) && !(ceros || tolower(columna) %in% medidas)) {
      next
    }
    enteros <- !any(dato("punto", logical(1))) && max(dato("maximo", numeric(1))) <= .Machine$integer.max
    decision[[columna]] <- if (enteros) "entero" else "real"
  }
  decision
}

# Convierte las columnas segun lo que decidio decidir_conversion().
aplicar_conversion <- function(datos, decision) {
  for (columna in names(decision)) {
    numeros <- as.numeric(datos[[columna]])
    datos[[columna]] <- if (decision[[columna]] == "entero") as.integer(numeros) else numeros
  }
  datos
}
