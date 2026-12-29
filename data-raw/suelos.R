# Completa los datos de Suelos (SUE) que usa sig_suelos().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/suelos.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. No descarga ningun
# producto: de cada zip lee solo el indice, con solicitudes parciales. Escribe un archivo:
#
#   data-raw/suelos_capas.csv   Una fila por serie y capa: el producto del INEGI que la
#       trae, su direccion, el nombre de su archivo en el zip y los tamaños del zip (bytes),
#       de los archivos de la capa, que son los que se descargan (bytes_capa), y de esos
#       archivos sin comprimir (bytes_sin_comprimir).
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma el registro
# con esta y las demas tablas.
#
# El servicio de productos del INEGI no dice de que serie ni de que tema es cada archivo. Si
# aparece una capa de todo el pais que no esta en la tabla, el script se detiene, sin
# escribir nada, y dice cual es. Para agregarla:
#
#   1. En data-raw/suelos_ediciones.csv, si la serie es nueva, una fila con year y hasta (el
#      primer y el ultimo año de su periodo, segun el diccionario de datos y los metadatos; si
#      dan dos años de inicio, el mas antiguo), base ("serie IV", "erosión"), titulo y formato.
#   2. En data-raw/suelos_capas.csv, una fila con year, capa, clave (la del producto) y
#      archivo. `capa` es "suelos", "perfiles", "erosion" o "sitios_erosion". Si el zip no
#      trae el archivo .prj de la capa, tambien proyeccion: la que dicen los metadatos, como
#      un codigo EPSG o un texto de PROJ, despues de comprobarla con las coordenadas de otra
#      serie. Las demas columnas se dejan vacias.
#   3. Correr otra vez este script, que completa la fila.
#
# No hace falta cambiar el codigo ni publicar otra version del paquete, salvo que la capa sea
# de otro tema: entonces se agrega su nombre a suelos_vocabulario() (R/suelos.R).

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/suelos_capas.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

archivo_capas <- "data-raw/suelos_capas.csv"

# Las columnas de texto quedan como texto (la clave de un producto parece un numero) y las
# demas, con su tipo
leer <- function(archivo) {
  interna("registro_tipificar")(utils::read.csv(
    archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
  ))
}

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos del paquete por
# unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos de Suelos:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

anteriores <- leer(archivo_capas)
ediciones <- leer("data-raw/suelos_ediciones.csv")
problemas <- character()
desconocidas <- setdiff(anteriores$capa, interna("suelos_vocabulario")())
if (length(desconocidas) > 0) {
  problemas <- c(problemas, paste0("Capas que no estan en el vocabulario: ", paste(desconocidas, collapse = ", "), "."))
}
if (anyDuplicated(anteriores[c("year", "capa")]) > 0) {
  problemas <- c(problemas, "Una serie tiene dos filas para la misma capa.")
}
sin_serie <- setdiff(anteriores$year, ediciones$year)
if (length(sin_serie) > 0) {
  problemas <- c(problemas, paste0(
    "Años que no estan en data-raw/suelos_ediciones.csv: ", paste(sin_serie, collapse = ", "), "."
  ))
}
detener_si_hay(problemas)

message("Consultando el servicio de productos del INEGI ...")
productos <- interna("suelos_registro_productos")()
capas <- interna("suelos_registro_completar")(anteriores, productos, interna("suelos_registro_archivos")(productos))
detener_si_hay(attr(capas, "problemas"))

utils::write.csv(capas, archivo_capas, row.names = FALSE, fileEncoding = "UTF-8", na = "")

llave <- function(tabla) paste(tabla$year, tabla$capa)
antes <- anteriores[match(llave(capas), llave(anteriores)), ]
otra <- antes$ruta != capas$ruta | is.na(antes$bytes) | antes$bytes != capas$bytes
message(
  "Datos de Suelos: ", nrow(capas), " capas de ", length(unique(capas$year)), " series (", sum(otra),
  " con otra direccion u otro tama\u00f1o). Falta armar el registro: Rscript data-raw/armar.R"
)
