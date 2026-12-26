# Genera los datos del Marco Geoestadistico que usa sig_mg().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/marcogeo.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx y tarda
# varios minutos: sondea mas de cinco mil direcciones. Escribe dos archivos:
#
#   data-raw/marcogeo_productos.csv  Productos completos del Marco
#       Geoestadistico: clave, titulo, edicion, escala, ruta y bytes. Salen del
#       servicio de productos del INEGI (tema 213, coleccion 4328).
#   data-raw/marcogeo_capas.csv      Descarga por capa: una fila por año y
#       capa, con el tamaño del archivo de todo el pais (bytes) y las entidades
#       que no tienen archivo (faltan). Sale de sondear cada direccion.
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma
# el registro con estas y las demas tablas.
#
# Una edicion nueva del Marco Geoestadistico aparece sola en estos dos CSV, pero
# sig_mg() no la ofrece hasta que se agrega, a mano, a
# data-raw/marcogeo_ediciones.csv: el script avisa cuando encuentra una. No hace
# falta cambiar el codigo ni publicar otra version, salvo que la edicion venga
# en otra forma.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/marcogeo_productos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")
# Las direcciones por capa se arman con la copia del registro que trae el
# paquete, no con la publicada
options(importinegi.registro = "paquete")

archivo_ediciones <- "data-raw/marcogeo_ediciones.csv"
archivo_productos <- "data-raw/marcogeo_productos.csv"
archivo_capas <- "data-raw/marcogeo_capas.csv"

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos
# del paquete por unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos del Marco Geoestadistico:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

ediciones <- interna("registro_tipificar")(utils::read.csv(
  archivo_ediciones, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
))
problemas <- character()

message("Consultando el servicio de productos del INEGI ...")
productos <- interna("marcogeo_registro_productos")()
sin_archivo <- productos$clave[is.na(productos$bytes)]
if (length(sin_archivo) > 0) {
  problemas <- c(problemas, paste0(
    "La direccion de estos productos no responde con un zip: ", paste(sin_archivo, collapse = ", "), "."
  ))
}
ausentes <- setdiff(ediciones$clave, productos$clave)
if (length(ausentes) > 0) {
  problemas <- c(problemas, paste0(
    "El servicio ya no lista estos productos de ", archivo_ediciones, ": ", paste(ausentes, collapse = ", "), "."
  ))
}
# Antes del sondeo, que es la parte lenta
detener_si_hay(problemas)

# Años de la descarga por capa: los de las ediciones que la usan y, si el
# INEGI ya lo publico, el siguiente.
years <- sort(unique(ediciones$year[ediciones$via == "B"]))
siguiente <- max(ediciones$year) + 1
hay_siguiente <- !is.na(interna("marcogeo_sondear")(interna("marcogeo_url_capa")(siguiente, "00", "ENT")))
if (hay_siguiente) {
  years <- c(years, siguiente)
}
capas <- interna("marcogeo_registro_capas")(years)
sin_entidades <- capas$year[capas$capa == "ENT" & is.na(capas$bytes)]
if (length(sin_entidades) > 0) {
  problemas <- c(problemas, paste0(
    "La descarga por capa ya no tiene estos a\u00f1os: ", paste(sin_entidades, collapse = ", "), "."
  ))
}

detener_si_hay(problemas)

utils::write.csv(productos, archivo_productos, row.names = FALSE, fileEncoding = "UTF-8", na = "")
utils::write.csv(capas, archivo_capas, row.names = FALSE, fileEncoding = "UTF-8", na = "")

nuevos <- productos[!productos$clave %in% ediciones$clave, ]
if (nrow(nuevos) > 0) {
  message(
    "\nProductos que no estan en ", archivo_ediciones, ". Para ofrecerlos hay que agregar ahi su fila; si se ",
    "descargan como producto completo, sus capas se escriben ademas en marcogeo_capas_producto() (R/marcogeo.R), ",
    "y la edicion pide una version nueva del paquete:"
  )
  message(paste0("  ", nuevos$clave, "  ", nuevos$edicion, "  ", nuevos$titulo, collapse = "\n"))
}
if (hay_siguiente) {
  message("\nLa descarga por capa ya tiene el a\u00f1o ", siguiente, ", que no esta en ", archivo_ediciones, ".")
}

message(
  "Datos del Marco Geoestadistico: ", nrow(productos), " productos y ", nrow(capas), " capas de ",
  length(unique(capas$year)), " a\u00f1os en la descarga por capa. Falta armar el registro: Rscript data-raw/armar.R"
)
