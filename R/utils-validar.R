# Utilidades internas: errores y validacion de argumentos ---------------------

# Detiene la funcion con un mensaje, sin mostrar la llamada interna.
detener <- function(...) {
  stop(..., call. = FALSE)
}

# Valor por omision cuando el primero es NULL.
`%||%` <- function(a, b) {
  if (is.null(a)) b else a
}

# Texto de un valor para los mensajes: "texto" entre comillas, numeros tal cual.
comillas <- function(valor) {
  if (is.character(valor)) paste0("\"", valor, "\"") else as.character(valor)
}

# Lista de opciones separadas por comas para los mensajes.
enumerar <- function(opciones, maximo = 40) {
  texto <- vapply(as.list(opciones), comillas, character(1))
  if (length(texto) > maximo) {
    texto <- c(texto[seq_len(maximo)], "...")
  }
  paste(texto, collapse = ", ")
}

# Verifica que el argumento sea un solo valor no faltante.
validar_escalar <- function(valor, argumento) {
  if (is.null(valor) || length(valor) != 1 || is.na(valor)) {
    detener("Falta indicar el argumento `", argumento, "` (un solo valor).")
  }
  valor
}

# Valida `year` contra los años de una funcion y lo devuelve como entero. Los
# tres errores tienen la forma comun del paquete: falta el año, no es un año
# (texto, decimales, TRUE) o no esta disponible. `nota` es un texto que se
# agrega al tercero, o una funcion que lo arma con el año ya leido. `cierre`
# es una frase que se agrega al final de los tres (por ejemplo, donde se
# consultan los periodos de cada año). El tercero termina con la fecha del
# registro consultado; si el año existe, pero esta version no lo lee, el error
# lo dice (ver registro_exigir_version()).
validar_year <- function(year, propios, funcion, nota = "", cierre = "") {
  propios <- sort(unique(propios))
  disponibles <- paste0("A\u00f1os disponibles en ", funcion, "(): ", enumerar(propios), ".", cierre)
  if (is.null(year) || length(year) != 1 || is.na(year)) {
    detener("Falta indicar el a\u00f1o en `year` (un solo valor). ", disponibles)
  }
  numero <- suppressWarnings(as.integer(as.character(year)))
  if (is.na(numero) || !grepl("^[0-9]{4}$", trimws(as.character(year)))) {
    detener("`year = ", comillas(year), "` no es un a\u00f1o. ", disponibles)
  }
  if (!numero %in% propios) {
    registro_exigir_version(funcion, numero)
    if (is.function(nota)) {
      nota <- nota(numero)
    }
    detener("`year = ", numero, "` no est\u00e1 disponible. ", nota, disponibles, registro_sello())
  }
  numero
}

# Valida `year` en las funciones de consulta, que admiten uno o varios años, y
# lo devuelve como enteros. Acepta numeros o texto, como las funciones de
# descarga, y no acepta decimales ni valores que no sean un año de cuatro
# digitos.
validar_years <- function(year) {
  forma <- "`year` debe ser uno o varios a\u00f1os de cuatro d\u00edgitos, por ejemplo `year = 2020`."
  if (is.logical(year) && !all(is.na(year))) {
    detener("`year = ", enumerar(year), "` no es un a\u00f1o. ", forma)
  }
  valores <- if (is.list(year)) unlist(year, use.names = FALSE) else year
  texto <- trimws(as.character(valores))
  if (length(texto) == 0 || anyNA(texto)) {
    detener(forma)
  }
  ajenos <- !grepl("^[0-9]{4}$", texto)
  if (any(ajenos)) {
    mostrados <- if (is.character(valores) || is.factor(valores)) as.character(valores)[ajenos] else texto[ajenos]
    if (!is.character(valores) && !is.factor(valores)) {
      mostrados <- paste(mostrados, collapse = ", ")
    } else {
      mostrados <- enumerar(mostrados)
    }
    detener("`year = ", mostrados, "` no es un a\u00f1o. ", forma)
  }
  as.integer(texto)
}

# Dice si un valor parece un año (un solo numero entero de 1900 a 2100).
parece_year <- function(valor) {
  if (length(valor) != 1 || is.na(valor) || !(is.numeric(valor) || is.character(valor))) {
    return(FALSE)
  }
  texto <- trimws(as.character(valor))
  grepl("^[0-9]{4}$", texto) && as.integer(texto) >= 1900L && as.integer(texto) <= 2100L
}

# Verifica que el argumento sea una de las opciones disponibles.
validar_opcion <- function(valor, opciones, argumento) {
  validar_escalar(valor, argumento)
  if (!as.character(valor) %in% as.character(opciones)) {
    detener(
      "`", argumento, " = ", comillas(valor), "` no es una opci\u00f3n v\u00e1lida. ",
      "Opciones disponibles: ", enumerar(opciones), "."
    )
  }
  valor
}

# Verifica que el argumento sea TRUE o FALSE.
validar_logico <- function(valor, argumento) {
  if (!is.logical(valor) || length(valor) != 1 || is.na(valor)) {
    detener("`", argumento, "` debe ser TRUE o FALSE.")
  }
  valor
}
