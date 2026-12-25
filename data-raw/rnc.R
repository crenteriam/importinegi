# Genera los datos de la Red Nacional de Caminos que usa sig_rnc().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/rnc.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. No
# descarga ningun producto: de cada edicion lee solo el indice de su zip, con
# solicitudes parciales. Escribe dos archivos:
#
#   data-raw/rnc_productos.csv  Ediciones de la Red Nacional de Caminos:
#       clave, titulo, edicion, formato, ruta y bytes. Salen del servicio de
#       productos del INEGI (programa 3221).
#   data-raw/rnc_capas.csv      Capas de cada edicion: una fila por año y
#       capa, con el tamaño de su descarga (bytes) y su tamaño sin comprimir.
#       Salen del indice del zip de cada edicion. En las ediciones en
#       GeoPackage, las capas son las del vocabulario y no llevan tamaño.
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma
# el registro con estas y las demas tablas.
#
# Una edicion nueva de la Red Nacional de Caminos aparece sola: sig_rnc() toma
# sus ediciones de estos CSV. El script avisa cuando encuentra una, para revisar
# que sus capas sean las del vocabulario (rnc_vocabulario(), en R/rnc.R).

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/rnc_productos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

archivo_productos <- "data-raw/rnc_productos.csv"
archivo_capas <- "data-raw/rnc_capas.csv"

leer_productos <- function() {
  utils::read.csv(
    archivo_productos, encoding = "UTF-8", na.strings = character(), stringsAsFactors = FALSE,
    colClasses = c(clave = "character", titulo = "character", edicion = "integer", formato = "character",
                   ruta = "character", bytes = "numeric")
  )
}

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos
# del paquete por unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos de la Red Nacional de Caminos:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

anteriores <- leer_productos()
vocabulario <- interna("rnc_vocabulario")()
problemas <- character()

message("Consultando el servicio de productos del INEGI ...")
productos <- interna("rnc_registro_productos")()
sin_archivo <- productos$clave[is.na(productos$bytes)]
if (length(sin_archivo) > 0) {
  problemas <- c(problemas, paste0(
    "La direccion de estos productos no responde con un zip: ", paste(sin_archivo, collapse = ", "), "."
  ))
}
ausentes <- setdiff(anteriores$clave, productos$clave)
if (length(ausentes) > 0) {
  problemas <- c(problemas, paste0(
    "El servicio ya no lista estas ediciones: ", paste(ausentes, collapse = ", "), "."
  ))
}
repetidos <- unique(productos$edicion[duplicated(productos$edicion)])
if (length(repetidos) > 0) {
  problemas <- c(problemas, paste0(
    "El servicio lista mas de un producto para estos a\u00f1os: ", paste(repetidos, collapse = ", "),
    ". sig_rnc() espera una edicion por a\u00f1o."
  ))
}
detener_si_hay(problemas)

capas <- interna("rnc_registro_capas")(productos)
# Cada edicion en shapefile debe tener, al menos, la red vial y las uniones
for (year in productos$edicion[productos$formato == "shp"]) {
  faltan <- setdiff(c("red_vial", "union"), capas$capa[capas$year == year])
  if (length(faltan) > 0) {
    problemas <- c(problemas, paste0(
      "En el producto de ", year, " no se encontraron estas capas: ", paste(faltan, collapse = ", "), "."
    ))
  }
}
detener_si_hay(problemas)

utils::write.csv(productos, archivo_productos, row.names = FALSE, fileEncoding = "UTF-8", na = "")
utils::write.csv(capas, archivo_capas, row.names = FALSE, fileEncoding = "UTF-8", na = "")

nuevos <- productos[!productos$clave %in% anteriores$clave, ]
if (nrow(nuevos) > 0) {
  message(
    "\nEdiciones nuevas de la Red Nacional de Caminos. Hay que revisar que sus capas sean las de ",
    "rnc_vocabulario() (R/rnc.R) antes de publicar el registro:"
  )
  for (i in seq_len(nrow(nuevos))) {
    halladas <- capas$capa[capas$year == nuevos$edicion[i]]
    message(
      "  ", nuevos$clave[i], "  ", nuevos$edicion[i], "  ", nuevos$formato[i], "  ", nuevos$titulo[i],
      if (nuevos$formato[i] == "shp") {
        paste0("  (capas del vocabulario que no trae: ",
               paste(setdiff(vocabulario$capa, halladas), collapse = ", "), ")")
      }
    )
  }
}

message(
  "Datos de la Red Nacional de Caminos: ", nrow(productos), " ediciones y ", nrow(capas), " capas. ",
  "Falta armar el registro: Rscript data-raw/armar.R"
)
