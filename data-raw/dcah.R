# Genera los datos de la Delimitacion de Colonias y otros Asentamientos Humanos que
# usa sig_dcah().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/dcah.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. No
# descarga ningun archivo: de cada zip lee solo el indice, con solicitudes
# parciales. Escribe dos archivos:
#
#   data-raw/dcah_productos.csv  Ediciones: clave, titulo, año del titulo (year) y
#       formato. Salen del servicio de productos del INEGI (programa 3374).
#   data-raw/dcah_archivos.csv   Los 33 archivos de cada edicion, uno de todo el
#       pais (entidad "00") y uno por entidad: su ruta, el tamaño del zip (bytes) y
#       el de los archivos de la capa, que son los que se descargan (bytes_capa).
#       Las rutas salen de la ficha de cada producto y los tamaños, del servidor.
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma
# el registro con estas y las demas tablas.
#
# Una edicion nueva se agrega sola. El script se detiene, sin escribir nada, si el
# INEGI cambia la forma de publicarla: un producto con otro titulo, dos productos
# del mismo año, un archivo de menos o un zip que no trae la capa de su entidad.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/dcah_productos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

archivo_productos <- "data-raw/dcah_productos.csv"
archivo_archivos <- "data-raw/dcah_archivos.csv"

leer_productos <- function() {
  utils::read.csv(
    archivo_productos, encoding = "UTF-8", na.strings = character(), stringsAsFactors = FALSE,
    colClasses = c(clave = "character", titulo = "character", year = "integer", formato = "character")
  )
}
leer_archivos <- function() {
  utils::read.csv(
    archivo_archivos, encoding = "UTF-8", na.strings = "", stringsAsFactors = FALSE,
    colClasses = c(year = "integer", entidad = "character", ruta = "character", bytes = "numeric",
                   bytes_capa = "numeric")
  )
}

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos
# del paquete por unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos de la Delimitacion de Colonias:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

anteriores <- leer_productos()
archivos_anteriores <- leer_archivos()
problemas <- character()

message("Consultando el servicio de productos del INEGI ...")
productos <- interna("dcah_registro_productos")()
ausentes <- setdiff(anteriores$clave, productos$clave)
if (length(ausentes) > 0) {
  problemas <- c(problemas, paste0(
    "El servicio ya no lista estos productos: ", paste(ausentes, collapse = ", "), "."
  ))
}
sin_year <- is.na(productos$year)
if (any(sin_year)) {
  problemas <- c(problemas, paste0(
    "Productos con un titulo que no se reconoce: ",
    paste0(productos$clave[sin_year], " (", productos$titulo[sin_year], ")", collapse = "; "),
    ". Hay que revisar dcah_year_titulo() (R/dcah-registro.R)."
  ))
}
repetidos <- unique(productos$year[duplicated(productos$year) & !sin_year])
if (length(repetidos) > 0) {
  varios <- productos$year %in% repetidos
  problemas <- c(problemas, paste0(
    "El servicio lista mas de un producto para un año: ",
    paste0(productos$clave[varios], " (", productos$titulo[varios], ")", collapse = "; "),
    ". Hay que decidir cual descarga sig_dcah()."
  ))
}
detener_si_hay(problemas)

archivos <- interna("dcah_registro_archivos")(productos)
esperadas <- sprintf("%02d", 0:32)
for (year in productos$year) {
  propias <- archivos$entidad[archivos$year == year]
  faltan <- setdiff(esperadas, propias)
  if (length(faltan) > 0 || anyDuplicated(propias) > 0) {
    problemas <- c(problemas, paste0(
      "La edicion ", year, " no tiene un archivo por entidad y uno de todo el pais",
      if (length(faltan) > 0) paste0(" (faltan: ", paste(faltan, collapse = ", "), ")"), "."
    ))
  }
}
detener_si_hay(problemas)

utils::write.csv(productos, archivo_productos, row.names = FALSE, fileEncoding = "UTF-8", na = "")
utils::write.csv(archivos, archivo_archivos, row.names = FALSE, fileEncoding = "UTF-8", na = "")

nuevos <- productos[!productos$clave %in% anteriores$clave, ]
if (nrow(nuevos) > 0) {
  message("\nEdiciones nuevas de la Delimitacion de Colonias. Hay que leer su capa antes de publicar el registro:")
  message(paste0("  ", nuevos$clave, "  ", nuevos$year, "  ", nuevos$titulo, collapse = "\n"))
}

llave <- function(tabla) paste(tabla$year, tabla$entidad)
comunes <- match(llave(archivos_anteriores), llave(archivos))
cambios <- sum(
  archivos_anteriores$ruta != archivos$ruta[comunes] | archivos_anteriores$bytes != archivos$bytes[comunes]
)
message(
  "Datos de la Delimitacion de Colonias: ", nrow(productos), " ediciones y ", nrow(archivos), " archivos (",
  cambios, " con otra direccion u otro tama\u00f1o). Falta armar el registro: Rscript data-raw/armar.R"
)
