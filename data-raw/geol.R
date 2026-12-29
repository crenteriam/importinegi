# Completa los datos de Geologia y Fisiografia (GEOL) que usa sig_geol().
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/geol.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx. No descarga ningun
# producto: de cada zip lee solo el indice, con solicitudes parciales (cerca de 450, para 154
# productos). Escribe dos archivos:
#
#   data-raw/geol_capas.csv    Una fila por capa y edicion: el producto del INEGI que la trae, su
#       direccion, el nombre de su archivo en el zip y los tamaños del zip (bytes), de los archivos
#       de la capa, que son los que se descargan (bytes_capa), y de esos archivos sin comprimir
#       (bytes_sin_comprimir). En las tres capas de la carta geologica, los tamaños son la suma de
#       las cartas.
#   data-raw/geol_cartas.csv   Una fila por carta a escala 1:250 000: su producto, su direccion y
#       el tamaño de cada capa.
#
# Para que el paquete los use hay que correr despues data-raw/armar.R, que arma el registro
# con estas y las demas tablas.
#
# El servicio de productos del INEGI no dice que capas trae cada zip ni cuales repiten a otras. Si
# aparece un producto o una capa que no esta en ninguna tabla, el script se detiene, sin escribir
# nada, y dice cual es. Hay tres posibilidades:
#
#   Es una capa nueva o una edicion nueva de una capa. En data-raw/geol_capas.csv se agrega una
#   fila con capa, base (el tema), descripcion, cobertura ("nacional"), clave (la del producto) y
#   archivo. Las demas columnas se dejan vacias y las completa este script. No hace falta cambiar
#   el codigo ni publicar otra version del paquete, salvo que sus archivos tengan otra forma
#   (data-raw/versiones.csv; `detalle` es el nombre de la capa). Si es otra edicion, la funcion sigue
#   descargando la primera y avisa que hay otra: una edicion corregida no cambia lo que ya devolvia
#   una llamada (regla D-13).
#
#   Es una carta. En data-raw/geol_cartas.csv se agrega una fila con carta, nombre, entidades y clave.
#   `entidades` son las claves de las que toca, separadas por comas, que salen de cruzar la carta
#   con los poligonos de sig_mg(): la lista del servicio esta mal en ocho. Una carta mas cambia lo que
#   devuelve `carta = "nacional"`: se consulta antes con el autor. La viñeta capas-geograficas lleva
#   una tabla con el nombre y las entidades de cada carta, y otra con el peso de cada capa:
#   test-documentacion.R falla si no se ponen al dia.
#
#   Repite a otra, o no se va a ofrecer. En data-raw/geol_omitidas.csv se agrega una fila con clave,
#   archivo (vacio si es todo el producto) y motivo.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/geol_capas.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

# Las columnas de texto quedan como texto (la clave de un producto parece un numero) y las
# demas, con su tipo
leer <- function(nombre) {
  interna("registro_tipificar")(utils::read.csv(
    file.path("data-raw", paste0(nombre, ".csv")), encoding = "UTF-8", colClasses = "character",
    na.strings = character(), stringsAsFactors = FALSE
  ))
}
escribir <- function(tabla, nombre) {
  utils::write.csv(
    tabla, file.path("data-raw", paste0(nombre, ".csv")), row.names = FALSE, fileEncoding = "UTF-8", na = ""
  )
}

# Todo o nada: si algo falla no se escribe nada, para no sustituir los datos del paquete por
# unos incompletos.
detener_si_hay <- function(problemas) {
  if (length(problemas) > 0) {
    message("\nNo se modificaron los datos de Geologia y Fisiografia:")
    message(paste0("  ", problemas, collapse = "\n"))
    quit(status = 1)
  }
}

capas <- leer("geol_capas")
cartas <- leer("geol_cartas")
omitidas <- leer("geol_omitidas")
problemas <- character()
claves_estados <- setdiff(interna("inegi_estados")()$clave, "00")
mal_escritas <- cartas$carta[is.na(vapply(cartas$carta, interna("geol_reconocer_carta"), character(1)))]
if (length(mal_escritas) > 0) {
  problemas <- c(problemas, paste0("Claves de carta mal escritas: ", paste(mal_escritas, collapse = ", "), "."))
}
if (!all(unlist(strsplit(cartas$entidades, ",", fixed = TRUE)) %in% claves_estados) || any(cartas$entidades == "")) {
  problemas <- c(problemas, "Una carta no tiene sus entidades, o una clave de entidad esta mal escrita.")
}
detener_si_hay(problemas)

message("Consultando el servicio de productos del INEGI ...")
productos <- interna("geol_registro_productos")()
# De lo que no se ofrece no hace falta leer el indice
usados <- productos[!productos$clave %in% omitidas$clave[omitidas$archivo == ""], ]
completas <- interna("geol_registro_completar")(
  capas, cartas, omitidas, productos, interna("geol_registro_archivos")(usados)
)
detener_si_hay(completas$problemas)

escribir(completas$capas, "geol_capas")
escribir(completas$cartas, "geol_cartas")

otra <- function(antes, despues, llave) {
  antes <- antes[match(do.call(paste, despues[llave]), do.call(paste, antes[llave])), ]
  sum(antes$ruta != despues$ruta | is.na(antes$bytes) | antes$bytes != despues$bytes)
}
message(
  "Datos de Geologia y Fisiografia: ", nrow(completas$capas), " capas (",
  otra(capas, completas$capas, c("capa", "edicion")), " con otra direccion u otro tama\u00f1o) y ",
  nrow(completas$cartas), " cartas (", otra(cartas, completas$cartas, "carta"),
  "). Falta armar el registro: Rscript data-raw/armar.R"
)
