# Genera los datos de Uso del Suelo y Vegetacion que usa sig_usyv().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/usyv.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. No
# descarga ningun producto: de cada serie lee solo el indice de su zip, con
# solicitudes parciales. Escribe dos archivos:
#
#   data-raw/usyv_productos.csv  Series de la Informacion de la Carta de Uso del
#       Suelo y Vegetacion a escala 1:250 000: clave, titulo, serie, año base
#       (year), edicion, formato, ruta y bytes. Salen del servicio de productos
#       del INEGI (programa 3220). El año base se anota a mano y se conserva, y
#       el tamaño sale del servidor.
#   data-raw/usyv_capas.csv      Capas de cada serie: una fila por año y capa, con
#       el nombre de su archivo, el tamaño de su descarga (bytes) y su tamaño sin
#       comprimir. Salen del indice del zip de cada serie.
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma
# el registro con estas y las demas tablas.
#
# Una serie nueva no se agrega sola: el script la encuentra y se detiene, porque
# hay que anotar su año base. Para eso se agrega a usyv_productos.csv una fila
# con su serie y su year, las demas columnas vacias, y se corre otra vez: el
# script completa la fila. Se detiene tambien si los nombres de sus archivos no
# son de los que reconoce usyv_nombre_capa() (R/usyv-registro.R).
# Tambien se detiene si el INEGI publica otro producto de una serie que ya esta:
# hay que decidir cual descarga sig_usyv() y anotar el otro en usyv_excluidos().

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/usyv_productos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

archivo_productos <- "data-raw/usyv_productos.csv"
archivo_capas <- "data-raw/usyv_capas.csv"

leer_productos <- function() {
  utils::read.csv(
    archivo_productos, encoding = "UTF-8", na.strings = character(), stringsAsFactors = FALSE,
    colClasses = c(clave = "character", titulo = "character", serie = "character", year = "integer",
                   edicion = "integer", formato = "character", ruta = "character", bytes = "numeric")
  )
}
leer_capas <- function() {
  utils::read.csv(
    archivo_capas, encoding = "UTF-8", na.strings = "", stringsAsFactors = FALSE,
    colClasses = c(year = "integer", capa = "character", archivo = "character", bytes = "numeric",
                   bytes_sin_comprimir = "numeric")
  )
}

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos
# del paquete por unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos de Uso del Suelo y Vegetacion:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

anteriores <- leer_productos()
capas_anteriores <- leer_capas()
problemas <- character()

message("Consultando el servicio de productos del INEGI ...")
productos <- interna("usyv_registro_productos")(series = anteriores[c("serie", "year")])
sin_archivo <- productos$clave[is.na(productos$bytes)]
if (length(sin_archivo) > 0) {
  problemas <- c(problemas, paste0(
    "La direccion de estos productos no responde con un zip: ", paste(sin_archivo, collapse = ", "), "."
  ))
}
# Una fila que solo tiene la serie y su año base todavia no tiene clave
ausentes <- setdiff(anteriores$clave[nzchar(anteriores$clave)], productos$clave)
if (length(ausentes) > 0) {
  problemas <- c(problemas, paste0(
    "El servicio ya no lista estos productos: ", paste(ausentes, collapse = ", "), "."
  ))
}
sin_year <- productos$serie[is.na(productos$year)]
if (length(sin_year) > 0) {
  problemas <- c(problemas, paste0(
    "Series nuevas, sin a\u00f1o base: ", paste(sin_year, collapse = ", "), ". Agrega a ", archivo_productos,
    " una fila con su serie y su year, y vuelve a correr el script."
  ))
}
repetidas <- unique(productos$serie[duplicated(productos$serie)])
if (length(repetidas) > 0) {
  varios <- productos$serie %in% repetidas
  problemas <- c(problemas, paste0(
    "El servicio lista mas de un producto para una serie: ",
    paste0(productos$clave[varios], " (", productos$titulo[varios], ", ", productos$edicion[varios], ")", collapse = "; "),
    ". Hay que decidir cual descarga sig_usyv() y anotar los otros en usyv_excluidos() (R/usyv-registro.R)."
  ))
}
detener_si_hay(problemas)

capas <- interna("usyv_registro_capas")(productos)
desconocidas <- capas[is.na(capas$capa), ]
if (nrow(desconocidas) > 0) {
  problemas <- c(problemas, paste0(
    "Archivos que no corresponden a una capa del vocabulario: ",
    paste0(desconocidas$archivo, " (", desconocidas$year, ")", collapse = ", "), "."
  ))
}
if (anyDuplicated(capas[, c("year", "capa")]) > 0) {
  problemas <- c(problemas, "Una serie tiene dos archivos para la misma capa.")
}
llave <- function(tabla) paste(tabla$year, tabla$capa)
perdidas <- setdiff(llave(capas_anteriores), llave(capas))
if (length(perdidas) > 0) {
  problemas <- c(problemas, paste0("Capas que ya no estan en su producto: ", paste(perdidas, collapse = ", "), "."))
}
detener_si_hay(problemas)

utils::write.csv(productos, archivo_productos, row.names = FALSE, fileEncoding = "UTF-8", na = "")
utils::write.csv(capas, archivo_capas, row.names = FALSE, fileEncoding = "UTF-8", na = "")

nuevos <- productos[!productos$clave %in% anteriores$clave, ]
if (nrow(nuevos) > 0) {
  message(
    "\nSeries nuevas de Uso del Suelo y Vegetacion. Hay que revisar sus capas antes de publicar el registro:"
  )
  for (i in seq_len(nrow(nuevos))) {
    message(
      "  ", nuevos$clave[i], "  serie ", nuevos$serie[i], "  ", nuevos$year[i], "  ", nuevos$titulo[i], "  (capas: ",
      paste(capas$capa[capas$year == nuevos$year[i]], collapse = ", "), ")"
    )
  }
}

message(
  "Datos de Uso del Suelo y Vegetacion: ", nrow(productos), " series y ", nrow(capas), " capas",
  if (anyNA(capas$bytes)) paste0(" (", sum(is.na(capas$bytes)), " sin tama\u00f1o)"),
  ". Falta armar el registro: Rscript data-raw/armar.R"
)
