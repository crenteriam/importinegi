# Genera la lista de archivos de microdatos del INEGI, la tabla mas grande del
# registro que usa el paquete.
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/registro.R
#   Rscript data-raw/armar.R
#
# Requiere conexion a internet con acceso a https://www.inegi.org.mx.
#
# Lee la lista de proyectos de data-raw/proyectos.csv, consulta el servicio de
# descargas del INEGI y escribe data-raw/registro_inegi.csv. Para que el paquete
# lo use hay que correr despues data-raw/armar.R, que arma el registro con esta
# y las demas tablas.
#
# Para agregar un proyecto o una edicion, anade una fila a proyectos.csv
# (pagina es la ruta de https://www.inegi.org.mx/programas/<pagina>/ y tipos,
# los tipos de documento del servicio de descargas que se consultan, separados
# por "|": 4 = microdatos, 5 = tabulados, 12 = datos abiertos) y vuelve a
# ejecutar el script.
# Si la pagina del proyecto no esta en la seccion de programas del sitio, se
# escribe su ruta completa, empezando con "/": la de la ETOE es
# "/investigacion/etoe" (https://www.inegi.org.mx/investigacion/etoe/).
#
# El DENUE (tipo 6) lleva ademas la tabla data-raw/denue_ediciones.csv, que se
# edita a mano: el INEGI no declara en el listado el clasificador de cada edicion.
# Este script dice que ediciones faltan en ella.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/proyectos.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
registro_construir <- utils::getFromNamespace("registro_construir", "importinegi")

proyectos <- utils::read.csv("data-raw/proyectos.csv", colClasses = "character",
                             stringsAsFactors = FALSE)
message("Consultando ", nrow(proyectos), " proyectos en el servicio de descargas del INEGI ...")
registro <- registro_construir(proyectos)
fallas <- attr(registro, "fallas")

# Todo o nada: si algun proyecto falla no se escribe nada, para no sustituir
# el registro del paquete por uno incompleto.
if (length(fallas) > 0 || nrow(registro) == 0) {
  message("\nNo se modifico el registro: fallaron ", length(fallas), " de ",
          nrow(proyectos), " proyectos.")
  message(paste0("  ", names(fallas), ": ", fallas, collapse = "\n"))
  quit(status = 1)
}

orden <- order(registro$proyecto, registro$edicion, registro$ruta, registro$url,
               registro$formato, na.last = TRUE)
registro <- registro[orden, ]
rownames(registro) <- NULL
attr(registro, "fallas") <- NULL

utils::write.csv(registro, "data-raw/registro_inegi.csv", row.names = FALSE,
                 fileEncoding = "UTF-8", na = "")

message(
  "Lista generada: ", nrow(registro), " archivos de ",
  length(unique(paste(registro$proyecto, registro$edicion))), " proyectos. ",
  "Falta armar el registro: Rscript data-raw/armar.R"
)
# La de julio de 2013 no se ofrece (ver denue_catalogo())
patrones <- utils::read.csv("data-raw/patrones.csv", colClasses = "character")
publicadas <- utils::getFromNamespace("registro_partes", "importinegi")(
  registro$titulo[registro$proyecto == "denue"], patrones$patron[patrones$clave == "denue_titulo"]
)$edicion
anotadas <- utils::read.csv("data-raw/denue_ediciones.csv", colClasses = "character")$clave
sin_anotar <- setdiff(publicadas, c(anotadas, "2013/07", NA))
if (length(sin_anotar) > 0) {
  message(
    "Ediciones del DENUE que faltan en data-raw/denue_ediciones.csv: ", paste(sort(sin_anotar), collapse = ", "),
    ". Las funciones no las ofrecen mientras no se anoten."
  )
}
resumen <- as.data.frame(table(proyecto = registro$proyecto, formato = registro$formato),
                         stringsAsFactors = FALSE)
resumen <- resumen[resumen$Freq > 0, ]
print(stats::xtabs(Freq ~ proyecto + formato, data = resumen))
