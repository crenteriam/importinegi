# Genera los datos del Continuo de Elevaciones Mexicano (CEM) que usa sig_cem().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/cem.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. No descarga
# ningun raster: de cada zip lee solo el indice, con solicitudes parciales (son unos
# 200). Escribe un archivo:
#
#   data-raw/cem_archivos.csv   Un archivo por version, resolucion y entidad ("00" es
#       todo el pais): su ruta, el tamaño del zip (bytes) y el de los archivos de la
#       capa, que son los que se descargan (bytes_capa). Si el INEGI publica uno en
#       partes, hay una fila por parte, sin bytes_capa. Los de todo el pais a 15 y 30
#       metros no estan: R no los puede abrir, y sig_cem() une las 32 entidades.
#
# Para que el paquete lo use hay que correr despues data-raw/armar.R, que arma el
# registro con esta y las demas tablas.
#
# Una version nueva se agrega a mano en data-raw/cem_productos.csv, con una fila por
# resolucion, porque los servicios del INEGI no dicen de que año es ni como son sus
# capas. El script se detiene, sin escribir nada, si encuentra una version o una
# resolucion que no esta ahi. No hace falta cambiar el codigo ni publicar otra version
# del paquete. Las columnas:
#
#   year        Año en que el INEGI publico la version. Es el que pide el usuario.
#   version     Como la nombra el INEGI ("4.0").
#   resolucion  Metros por lado de cada celda.
#   titulo      Lo que muestra bases_importinegi().
#   formato     "tif" o "bil": el del raster dentro del zip.
#   franja      Vacio, o lo que el archivo de una entidad trae alrededor de ella, como
#               se dice en el mensaje ("5 kilometros"...). Se mide con el limite del
#               Marco Geoestadistico.
#   sin_islas   Vacio, o las claves de las entidades a las que les faltan islas.
#   oeste, norte
#               Vacios si todas las entidades comparten la misma cuadricula. Si no, la
#               esquina superior izquierda de una celda de la cuadricula de la que
#               salieron (la del archivo de todo el pais): sig_cem() lleva a ella cada
#               entidad para unirlas. Si se dejan vacios y las entidades no coinciden,
#               sig_cem() no las une y lo dice.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/cem_productos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

archivo_productos <- "data-raw/cem_productos.csv"
archivo_archivos <- "data-raw/cem_archivos.csv"

# Las columnas de texto quedan como texto ("4.0", "01") y las demas, con su tipo
leer <- function(archivo) {
  interna("registro_tipificar")(utils::read.csv(
    archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
  ))
}

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos
# del paquete por unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos del Continuo de Elevaciones Mexicano:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

productos <- leer(archivo_productos)
anteriores <- leer(archivo_archivos)
problemas <- character()

message("Consultando los servicios del Continuo de Elevaciones Mexicano ...")
versiones <- interna("cem_registro_versiones")()
nombrar <- function(tabla) paste0(tabla$version, " a ", tabla$resolucion, " metros")
nuevas <- setdiff(nombrar(versiones), nombrar(productos))
if (length(nuevas) > 0) {
  problemas <- c(problemas, paste0(
    "El INEGI publico versiones o resoluciones que no estan en ", archivo_productos, ": ",
    paste(nuevas, collapse = "; "), ". Hay que leer sus capas y agregar ahi sus filas."
  ))
}
ausentes <- setdiff(nombrar(productos), nombrar(versiones))
if (length(ausentes) > 0) {
  problemas <- c(problemas, paste0(
    "El INEGI ya no lista estas versiones o resoluciones: ", paste(ausentes, collapse = "; "), "."
  ))
}
detener_si_hay(problemas)

archivos <- interna("cem_registro_archivos")(productos, versiones)
for (i in seq_len(nrow(productos))) {
  propias <- archivos$entidad[archivos$year == productos$year[i] & archivos$resolucion == productos$resolucion[i]]
  faltan <- setdiff(sprintf("%02d", 1:32), propias)
  if (length(faltan) > 0) {
    problemas <- c(problemas, paste0(
      "La version ", nombrar(productos[i, ]), " no tiene un archivo por entidad (faltan: ",
      paste(faltan, collapse = ", "), ")."
    ))
  }
}
detener_si_hay(problemas)

utils::write.csv(archivos, archivo_archivos, row.names = FALSE, fileEncoding = "UTF-8", na = "")

llave <- function(tabla) paste(tabla$year, tabla$resolucion, tabla$entidad, tabla$parte)
comunes <- match(llave(anteriores), llave(archivos))
cambios <- sum(
  is.na(comunes) | anteriores$ruta != archivos$ruta[comunes] | anteriores$bytes != archivos$bytes[comunes],
  na.rm = TRUE
)
message(
  "Datos del Continuo de Elevaciones Mexicano: ", length(unique(productos$version)), " versiones y ", nrow(archivos),
  " archivos (", cambios, " con otra direccion u otro tama\u00f1o). Falta armar el registro: Rscript data-raw/armar.R"
)
