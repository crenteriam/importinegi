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
# agrega al tercero, o una funcion que lo arma con el año ya leido.
validar_year <- function(year, propios, funcion, nota = "") {
  propios <- sort(unique(propios))
  disponibles <- paste0("A\u00f1os disponibles en ", funcion, "(): ", enumerar(propios), ".")
  if (is.null(year) || length(year) != 1 || is.na(year)) {
    detener("Falta indicar el a\u00f1o en `year` (un solo valor). ", disponibles)
  }
  numero <- suppressWarnings(as.integer(as.character(year)))
  if (is.na(numero) || !grepl("^[0-9]{4}$", trimws(as.character(year)))) {
    detener("`year = ", comillas(year), "` no es un a\u00f1o. ", disponibles)
  }
  if (!numero %in% propios) {
    if (is.function(nota)) {
      nota <- nota(numero)
    }
    detener("`year = ", numero, "` no est\u00e1 disponible. ", nota, disponibles)
  }
  numero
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
