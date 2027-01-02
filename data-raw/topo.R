# Completa los datos de Topografia Base (TOPO) que usa sig_topo().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/topo.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx y a https://gaia.inegi.org.mx. No
# descarga ningun producto: de cada zip lee solo el indice, con solicitudes parciales (cerca de 45, para
# cinco productos y 32 archivos por entidad). Escribe tres archivos:
#
#   data-raw/topo_productos.csv    Una fila por edicion y escala: el producto del INEGI, su titulo, su
#       direccion y el tamaño de su zip (bytes).
#   data-raw/topo_capas.csv        Una fila por capa de cada edicion: los archivos que la forman, lo que
#       pesa su descarga (bytes_capa) y lo que ocupa sin comprimir (bytes_sin_comprimir).
#   data-raw/topo_entidades.csv    Una fila por archivo de entidad: la edicion a la que pertenece, su
#       direccion y su tamaño.
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma el registro
# con estas y las demas tablas.
#
# Lo que cambia solo, sin anotar nada: los tamaños, las direcciones y los archivos por entidad. El INEGI los
# publica siempre en la misma direccion; cuando los sustituye por los de otra edicion, el script lo ve en
# sus metadatos y cambia el año. Desde entonces sig_topo() ofrece `estado` en esa edicion y ya no en la
# anterior, cuyos archivos por entidad dejaron de existir.
#
# Si aparece un producto o una capa que no esta en ninguna tabla, el script se detiene, sin escribir nada, y
# dice cual es. Hay cuatro posibilidades:
#
#   Es una edicion nueva. En data-raw/topo_productos.csv se agrega una fila con year, escala (50000 o 250000) y
#   clave. Las demas columnas se dejan vacias y las completa este script. No hace falta cambiar el codigo
#   ni publicar otra version del paquete, salvo que sus archivos tengan otra forma
#   (data-raw/versiones.csv; `detalle` es la escala, "1:50 000").
#
#   Es un producto que no se va a ofrecer. En data-raw/topo_omitidas.csv se agrega una fila con clave, capa
#   (vacia si es todo el producto) y motivo.
#
#   Es una capa nueva. En data-raw/topo_nombres.csv se agrega una fila con capa, tema y descripcion, en el
#   orden en que va en la viñeta. capas-geograficas lleva una tabla con las capas: test-documentacion.R
#   falla si no se pone al dia.
#
#   Las partes de una capa vienen en un zip dentro del producto, como en 2023. sig_topo() no las lee: se
#   anota en data-raw/topo_omitidas.csv, con la clave del producto y la capa.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/topo_productos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

# Las columnas de texto quedan como texto (la clave de un producto parece un numero) y las
# demas, con su tipo. En el registro la escala es un texto
leer <- function(nombre) {
  tabla <- interna("registro_tipificar")(utils::read.csv(
    file.path("data-raw", paste0(nombre, ".csv")), encoding = "UTF-8", colClasses = "character",
    na.strings = character(), stringsAsFactors = FALSE
  ))
  if ("escala" %in% names(tabla)) {
    tabla$escala <- as.integer(tabla$escala)
  }
  tabla
}
escribir <- function(tabla, nombre) {
  utils::write.csv(
    tabla, file.path("data-raw", paste0(nombre, ".csv")), row.names = FALSE, fileEncoding = "UTF-8", na = ""
  )
}
# Los numeros redondos se escriben completos, y no como "1e+05"
options(scipen = 100)

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos del paquete por
# unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos de Topografia:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

productos <- leer("topo_productos")
capas <- leer("topo_capas")
entidades <- leer("topo_entidades")
nombres <- leer("topo_nombres")
omitidas <- leer("topo_omitidas")
problemas <- character()
if (anyNA(productos$year) || anyNA(productos$escala) || any(productos$clave == "")) {
  problemas <- c(problemas, "Una fila de topo_productos.csv no tiene su year, su escala o su clave.")
}
if (any(nombres$tema == "" | nombres$descripcion == "")) {
  problemas <- c(problemas, "Una capa de topo_nombres.csv no tiene su tema o su descripcion.")
}
if (!identical(sort(entidades$entidad), setdiff(interna("inegi_estados")()$clave, "00"))) {
  problemas <- c(problemas, "topo_entidades.csv no tiene una fila por cada una de las 32 entidades.")
}
detener_si_hay(problemas)

message("Consultando el servicio de productos del INEGI ...")
servicio <- interna("topo_registro_productos")()
# De lo que no se ofrece no hace falta leer el indice
usados <- servicio[servicio$clave %in% productos$clave, ]
completas <- interna("topo_registro_completar")(
  productos, capas, nombres, omitidas, servicio, interna("topo_registro_archivos")(usados),
  interna("topo_registro_entidades")(entidades)
)
detener_si_hay(completas$problemas)

escribir(completas$productos, "topo_productos")
escribir(completas$capas, "topo_capas")
escribir(completas$entidades, "topo_entidades")

otras <- function(antes, despues, llave, columna) {
  antes <- antes[match(do.call(paste, despues[llave]), do.call(paste, antes[llave])), ]
  sum(is.na(antes[[columna]]) | antes[[columna]] != despues[[columna]])
}
message(
  "Datos de Topografia: ", nrow(completas$productos), " ediciones (",
  otras(productos, completas$productos, c("year", "escala"), "bytes"), " con otro tama\u00f1o), ", nrow(completas$capas),
  " capas (", otras(capas, completas$capas, c("year", "escala", "capa"), "bytes_capa"), ") y ", nrow(completas$entidades),
  " archivos por entidad de ", completas$entidades$year[1], " (", otras(entidades, completas$entidades, "entidad", "bytes"),
  "). Falta armar el registro: Rscript data-raw/armar.R"
)
