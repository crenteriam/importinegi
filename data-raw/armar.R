# Arma el registro que consulta el paquete con las tablas de data-raw.
#
# Uso, desde la carpeta raiz del paquete, despues de cambiar cualquiera de los
# CSV (a mano o con registro.R, ca.R, cem.R, dcah.R, ena.R, enaproce.R, geol.R, marcogeo.R, rnc.R,
# suelos.R, topo.R o usyv.R):
#
#   Rscript data-raw/armar.R
#   Rscript data-raw/armar.R --permitir-cambios
#   Rscript data-raw/armar.R --fecha-nueva
#
# No usa la red. Escribe dos archivos con el mismo contenido:
#
#   registro/v1/registro.json  El registro que se publica en GitHub y que el
#                              paquete consulta en linea. Su ruta esta escrita
#                              en las versiones ya instaladas: no se mueve ni se
#                              renombra. Lleva una fila por linea, para que se
#                              vea que cambia de una publicacion a otra.
#   R/sysdata.rda              La copia que trae el paquete (`registro_interno`). Lleva
#                              ademas lo que no esta en el registro: `ca_interno`, con
#                              los municipios, el diccionario y las notas de ca()
#                              (ca_municipios.csv, ca_diccionario.csv y ca_notas.csv);
#                              `ena_interno`, con las notas de ena() (ena_notas.csv), y
#                              `geol_interno`, con las palabras con que sig_geol()
#                              repara el texto de la petrografia (geol_palabras.csv).
#
# Antes de escribir compara lo que se podria descargar con el registro nuevo y
# con el anterior: que bases de datos se agregan, cuales cambian o desaparecen y
# que direcciones son otras. El registro agrega, no altera (regla D-13): si
# desaparece una base, o si otra edicion o tabla pasa a ser la que se descarga
# por omision, se detiene sin escribir nada. Casi siempre es un error (por
# ejemplo, un CSV guardado con los acentos dañados o en otro orden). Si de verdad
# hay que hacerlo, se corre con --permitir-cambios.
#
# Lo que se agrega se lee antes de publicarlo. El texto se revisa con
# "Rscript data-raw/fidelidad.R texto:cngmd-2027" (la funcion y el año), que busca
# acentos dañados en las tablas, en los catalogos y en los diccionarios.
#
# La fecha del registro es la del dia en que cambio su contenido y nunca es
# anterior a la del registro que sustituye, porque el paquete usa siempre el mas
# reciente. Si se deshace un cambio ya publicado (con Revert, en GitHub), el
# registro vuelve a su fecha anterior y quien ya tiene el otro no lo tomaria:
# --fecha-nueva le pone la del dia, aunque su contenido no haya cambiado. Lo hace
# solo publicar-registro.yaml.
#
# Las tablas:
#
#   archivos          registro_inegi.csv, que genera registro.R.
#   ca_tablas, ca_solo_excel
#                     ca_tablas.csv y ca_solo_excel.csv (ca.R).
#   cem_archivos      cem_archivos.csv (cem.R).
#   dcah_productos, dcah_archivos
#                     dcah_productos.csv y dcah_archivos.csv (dcah.R).
#   ena_tablas, ena_correcciones, ena_solo_excel
#                     ena_tablas.csv, ena_correcciones.csv y ena_solo_excel.csv (ena.R).
#   enaproce_bases, enaproce_cuadros, enaproce_sectores, enaproce_correcciones
#                     Los CSV con el mismo nombre (enaproce.R).
#   geol_capas, geol_cartas
#                     geol_capas.csv y geol_cartas.csv (geol.R).
#   mg_productos, mg_capas
#                     marcogeo_productos.csv y marcogeo_capas.csv (marcogeo.R).
#   rnc_productos, rnc_capas
#                     rnc_productos.csv y rnc_capas.csv (rnc.R).
#   suelos_capas      suelos_capas.csv (se anota a mano y la completa suelos.R).
#   topo_productos, topo_capas, topo_entidades
#                     topo_productos.csv, topo_capas.csv y topo_entidades.csv (topo.R).
#   usyv_productos, usyv_capas
#                     usyv_productos.csv y usyv_capas.csv (usyv.R).
#   Las demas se editan a mano cuando el INEGI publica una edicion:
#   poblacion_bases, poblacion_tablas, enadid_bases, enadid_tablas, enasem_bases,
#   enasem_tablas, enif_bases, enif_tablas, enigh_tablas, enut_bases, enut_tablas,
#   endutih_bases, endutih_tablas, ce_ediciones, denue_ediciones, cem_productos,
#   suelos_ediciones, topo_nombres, mg_ediciones (marcogeo_ediciones.csv),
#   gobierno_modulos y patrones. Cada columna se explica junto a la funcion que lee la
#   tabla, en R/.
#   versiones         Ediciones que cambiaron de forma y desde que version del
#                     paquete se leen (ver registro_pide_version()).
#   direcciones.csv   Lugares donde se publica el registro. El paquete usa los de
#                     su copia y los del ultimo registro que consulto: un
#                     respaldo nuevo se agrega aqui.
#
# Se pueden agregar tablas y columnas, pero no quitar: las versiones instaladas
# del paquete rechazan un registro al que le falta algo de lo que usan, y se
# quedarian con su ultima copia. El script se detiene si desaparece una. Si
# hiciera falta otra forma, se publica en registro/v2 y la v1 se conserva.

if (!file.exists("DESCRIPTION") || !file.exists("data-raw/registro_inegi.csv")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop(
    "Esta sesion de R no trabaja en UTF-8 (", Sys.getlocale("LC_CTYPE"), ") y guardaria los acentos dañados. ",
    "Ejecuta el script con LC_ALL=C.UTF-8."
  )
}
permitir_cambios <- "--permitir-cambios" %in% commandArgs(trailingOnly = TRUE)
fecha_nueva <- "--fecha-nueva" %in% commandArgs(trailingOnly = TRUE)

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE)
} else {
  loadNamespace("importinegi")
}
interna <- function(nombre) utils::getFromNamespace(nombre, "importinegi")

archivo_json <- "registro/v1/registro.json"
origen <- c(
  archivos = "registro_inegi",
  poblacion_bases = "poblacion_bases", poblacion_tablas = "poblacion_tablas",
  enadid_bases = "enadid_bases", enadid_tablas = "enadid_tablas",
  enasem_bases = "enasem_bases", enasem_tablas = "enasem_tablas",
  enif_bases = "enif_bases", enif_tablas = "enif_tablas",
  enigh_tablas = "enigh_tablas",
  enut_bases = "enut_bases", enut_tablas = "enut_tablas",
  endutih_bases = "endutih_bases", endutih_tablas = "endutih_tablas",
  ca_tablas = "ca_tablas", ca_solo_excel = "ca_solo_excel",
  ena_tablas = "ena_tablas", ena_correcciones = "ena_correcciones", ena_solo_excel = "ena_solo_excel",
  enaproce_bases = "enaproce_bases", enaproce_cuadros = "enaproce_cuadros",
  enaproce_sectores = "enaproce_sectores", enaproce_correcciones = "enaproce_correcciones",
  ce_ediciones = "ce_ediciones",
  denue_ediciones = "denue_ediciones",
  cem_productos = "cem_productos", cem_archivos = "cem_archivos",
  dcah_productos = "dcah_productos", dcah_archivos = "dcah_archivos",
  geol_capas = "geol_capas", geol_cartas = "geol_cartas",
  mg_ediciones = "marcogeo_ediciones", mg_productos = "marcogeo_productos", mg_capas = "marcogeo_capas",
  rnc_productos = "rnc_productos", rnc_capas = "rnc_capas",
  suelos_ediciones = "suelos_ediciones", suelos_capas = "suelos_capas",
  topo_productos = "topo_productos", topo_capas = "topo_capas", topo_entidades = "topo_entidades",
  topo_nombres = "topo_nombres",
  usyv_productos = "usyv_productos", usyv_capas = "usyv_capas",
  gobierno_modulos = "gobierno_modulos",
  patrones = "patrones", versiones = "versiones"
)

# Todo o nada: si algo falla no se escribe nada.
terminar <- function(...) {
  message("\nNo se modifico el registro. ", ...)
  quit(status = 1)
}

# Tablas -------------------------------------------------------------------------

leer_csv <- function(nombre) {
  archivo <- file.path("data-raw", paste0(nombre, ".csv"))
  tabla <- utils::read.csv(
    archivo, encoding = "UTF-8", colClasses = "character", na.strings = character(), stringsAsFactors = FALSE
  )
  textos <- unlist(tabla, use.names = FALSE)
  if (!all(validUTF8(textos)) || any(grepl("<U\\+[0-9A-F]{4,}>|\ufffd|\u00c3[\u0080-\u00bf]", textos))) {
    terminar(archivo, " tiene los acentos dañados: hay que volver a generarlo en una sesion en UTF-8.")
  }
  tabla
}
tablas <- lapply(origen, leer_csv)
direcciones <- leer_csv("direcciones")$direccion

# Columnas que no se repiten en cada tabla que se edita a mano
claves <- list(
  poblacion_bases = c("programa", "year", "base"), poblacion_tablas = c("programa", "year", "base", "tabla"),
  enadid_bases = c("year", "base"), enadid_tablas = c("year", "base", "tabla"),
  enasem_bases = c("year", "base"), enasem_tablas = c("year", "base", "tabla"),
  enif_bases = c("year", "base"), enif_tablas = c("year", "base", "tabla"),
  enigh_tablas = c("programa", "year", "tabla"), enut_bases = c("year", "base"),
  enut_tablas = c("year", "base", "tabla"), endutih_bases = c("year", "base"),
  endutih_tablas = c("year", "base", "tabla"), ca_tablas = c("year", "tabla", "niveles"),
  ca_solo_excel = c("year", "tabla"), ena_tablas = c("year", "tabla"),
  ena_correcciones = c("year", "tabla", "fila", "columna"), ena_solo_excel = c("year", "tabla"),
  enaproce_bases = c("year", "base"), enaproce_cuadros = c("year", "grupo", "tabla"), enaproce_sectores = "clave",
  enaproce_correcciones = c("year", "entidad", "tabla", "variable", "sector"),
  ce_ediciones = "edicion", denue_ediciones = c("year", "mes"),
  cem_productos = c("year", "resolucion"),
  geol_capas = c("capa", "edicion"), geol_cartas = "carta",
  suelos_ediciones = "year", suelos_capas = c("year", "capa"),
  topo_productos = c("year", "escala"), topo_capas = c("year", "escala", "capa"),
  topo_entidades = c("year", "escala", "entidad"), topo_nombres = "capa",
  mg_ediciones = c("year", "version", "etiqueta"), gobierno_modulos = c("programa", "modulo"), patrones = "clave",
  versiones = c("funcion", "year", "detalle")
)
for (nombre in names(claves)) {
  repetidas <- duplicated(tablas[[nombre]][claves[[nombre]]])
  if (any(repetidas)) {
    terminar(
      "data-raw/", origen[[nombre]], ".csv tiene filas repetidas: ",
      paste(do.call(paste, tablas[[nombre]][repetidas, claves[[nombre]], drop = FALSE]), collapse = "; "), "."
    )
  }
}

# Un producto sin direccion es una fila que se anoto a mano y falta completar
con_producto <- c(
  "cem_archivos", "dcah_archivos", "mg_productos", "rnc_productos", "suelos_capas", "topo_productos", "usyv_productos"
)
for (nombre in con_producto) {
  if (!all(startsWith(tablas[[nombre]]$ruta, "/"))) {
    terminar("data-raw/", origen[[nombre]], ".csv tiene un producto sin direccion: corre antes el script que lo genera.")
  }
}

geol_nacionales <- tablas$geol_capas[tablas$geol_capas$cobertura == "nacional", ]
if (!all(startsWith(c(geol_nacionales$ruta, tablas$geol_cartas$ruta), "/"))) {
  terminar("data-raw/geol_capas.csv o geol_cartas.csv tiene un producto sin direccion.")
}

# Las versiones del Continuo de Elevaciones Mexicano se anotan a mano, y cem.R agrega
# sus archivos: uno por entidad, en cada resolucion
cem_llave <- function(tabla) paste(tabla$year, "a", tabla$resolucion, "metros")
cem_entidades <- unique(tablas$cem_archivos[tablas$cem_archivos$entidad != "00", c("year", "resolucion", "entidad")])
cem_cuenta <- table(factor(cem_llave(cem_entidades), cem_llave(tablas$cem_productos)))
if (any(cem_cuenta != 32)) {
  terminar(
    "data-raw/cem_archivos.csv no tiene los 32 archivos por entidad de ",
    paste(names(cem_cuenta)[cem_cuenta != 32], collapse = "; "), ": corre antes data-raw/cem.R."
  )
}

# Las series de Suelos tambien se anotan a mano: cada una tiene sus capas
if (!setequal(tablas$suelos_ediciones$year, tablas$suelos_capas$year)) {
  terminar("Las series de data-raw/suelos_ediciones.csv no son las de data-raw/suelos_capas.csv.")
}

# Cada base de la ENAPROCE tiene su archivo en el listado del INEGI y sus cuadros
enaproce_archivos <- tablas$archivos[tablas$archivos$proyecto == "enaproce", ]
enaproce_sin <- !paste(tablas$enaproce_bases$year, tablas$enaproce_bases$archivo) %in%
  paste(enaproce_archivos$edicion, basename(enaproce_archivos$url)) |
  !paste(tablas$enaproce_bases$year, tablas$enaproce_bases$grupo) %in%
    paste(tablas$enaproce_cuadros$year, tablas$enaproce_cuadros$grupo)
if (any(enaproce_sin)) {
  terminar(
    "A data-raw/enaproce_bases.csv le falta el archivo o los cuadros de ",
    paste(tablas$enaproce_bases$base[enaproce_sin], tablas$enaproce_bases$year[enaproce_sin], collapse = ", "),
    ": corre antes data-raw/registro.R y data-raw/enaproce.R."
  )
}

# Las capas y los archivos por entidad de Topografia son de una de sus ediciones, y cada capa tiene su
# tema y su descripcion
topo_llave <- function(tabla) paste(tabla$year, "a escala", tabla$escala)
if (!setequal(topo_llave(tablas$topo_productos), topo_llave(tablas$topo_capas))) {
  terminar("Las ediciones de data-raw/topo_productos.csv no son las de data-raw/topo_capas.csv.")
}
if (!all(topo_llave(tablas$topo_entidades) %in% topo_llave(tablas$topo_productos))) {
  terminar("data-raw/topo_entidades.csv tiene archivos de una edicion que no esta en data-raw/topo_productos.csv.")
}
topo_sin_nombre <- setdiff(tablas$topo_capas$capa, tablas$topo_nombres$capa)
if (length(topo_sin_nombre) > 0) {
  terminar("Faltan en data-raw/topo_nombres.csv estas capas: ", paste(topo_sin_nombre, collapse = ", "), ".")
}

# Registro en texto ----------------------------------------------------------------

fila_json <- function(valores) {
  as.character(jsonlite::toJSON(unname(as.character(valores))))
}
tabla_json <- function(tabla) {
  filas <- as.matrix(tabla)
  paste0(
    "{\"columnas\": ", fila_json(names(tabla)), ", \"filas\": [",
    if (nrow(filas) > 0) paste0("\n", paste(apply(filas, 1, fila_json), collapse = ",\n"), "\n"), "]}"
  )
}
cuerpo <- paste0(
  "\"direcciones\": ", fila_json(direcciones), ",\n\"tablas\": {\n",
  paste0("\"", names(tablas), "\": ", vapply(tablas, tabla_json, character(1)), collapse = ",\n"), "\n}\n}\n"
)
escribir <- function(fecha, archivo) {
  texto <- paste0("{\n\"esquema\": ", interna("registro_esquema")(), ",\n\"fecha\": \"", fecha, "\",\n", cuerpo)
  conexion <- file(archivo, open = "wb")
  on.exit(close(conexion))
  writeBin(charToRaw(enc2utf8(texto)), conexion)
}

# Nombres de las tablas de un registro y de sus columnas (tabla$columna).
forma <- function(registro) {
  unlist(lapply(names(registro), function(nombre) c(nombre, paste0(nombre, "$", names(registro[[nombre]])))))
}

# El registro anterior. Una tabla que todavia no tenia queda sin filas, y una
# columna, vacia, para que se pueda comparar; el atributo "forma" dice las que
# tenia.
leer_anterior <- function() {
  crudo <- tryCatch(jsonlite::fromJSON(archivo_json), error = function(e) NULL)
  modelo <- lapply(crudo$tablas, function(tabla) stats::setNames(as.list(tabla$columnas), tabla$columnas))
  registro <- if (length(modelo) > 0) interna("registro_leer")(archivo_json, modelo = modelo)
  if (is.null(registro)) {
    terminar(archivo_json, " no se puede leer: recupera el ultimo que se publico antes de armar otro.")
  }
  for (nombre in names(tablas)) {
    if (is.null(registro[[nombre]])) {
      registro[[nombre]] <- interna("registro_tipificar")(tablas[[nombre]])[0, ]
    }
    registro[[nombre]][setdiff(names(tablas[[nombre]]), names(registro[[nombre]]))] <- ""
  }
  attr(registro, "forma") <- forma(modelo)
  registro
}
anterior <- if (file.exists(archivo_json)) leer_anterior()
fecha <- as.character(Sys.Date())
if (!is.null(anterior)) {
  perdidas <- setdiff(attr(anterior, "forma"), forma(tablas))
  if (length(perdidas) > 0) {
    terminar(
      "Al registro nuevo le faltan tablas o columnas que tenia el anterior: ", paste(perdidas, collapse = ", "),
      ". Las versiones instaladas del paquete lo rechazarian y se quedarian con su ultima copia: regresa las tablas ",
      "o las columnas."
    )
  }
  # No retrocede, aunque el anterior se haya armado donde ya era el dia siguiente
  # (las tareas de GitHub usan la hora UTC)
  fecha <- max(fecha, attr(anterior, "generado"))
  # Si nada cambio, conserva la suya
  prueba <- tempfile(fileext = ".json")
  escribir(attr(anterior, "generado"), prueba)
  if (!fecha_nueva && identical(unname(tools::md5sum(prueba)), unname(tools::md5sum(archivo_json)))) {
    fecha <- attr(anterior, "generado")
  }
}
nuevo_json <- tempfile(fileext = ".json")
escribir(fecha, nuevo_json)
# El paquete tiene que aceptarlo: tablas completas y direcciones del INEGI
nuevo <- interna("registro_leer")(nuevo_json, modelo = tablas)
if (is.null(nuevo)) {
  terminar("El paquete rechaza el registro armado: revisa que todas las direcciones sean del INEGI.")
}

# Comparacion ----------------------------------------------------------------------

# Lo que se puede descargar con un registro: las bases de datos, como las
# muestra bases_importinegi(); lo que se descarga de cada una cuando no se indica
# la tabla o la edicion, y la direccion de cada archivo y producto.
ofrece <- function(registro) {
  attr(registro, "vence") <- Sys.time() + 3600
  anteriores <- options(importinegi.registro = "github")
  on.exit(options(anteriores))
  interna("memoria_borrar")()
  interna("memoria_guardar")("registro_vigente", registro)
  bases <- interna("bases_importinegi")()
  claves <- paste0(
    bases$proyecto, " ", bases$year, " ", ifelse(is.na(bases$modulo), "", paste0(bases$modulo, " ")), bases$base
  )
  # Por omision se descarga la primera tabla o, en estas encuestas, todas
  todas <- bases$proyecto %in% c("enadid", "enasem", "endutih", "enif", "enoe", "enut", "etoe")
  tablas <- ifelse(todas, bases$tablas, sub(",.*$", "", bases$tablas))
  # La primera edicion de cada censo economico es la que se descarga por omision
  ce <- bases[bases$proyecto == "ce", ]
  ce <- ce[!duplicated(ce$year), ]
  denue <- registro$denue_ediciones[registro$denue_ediciones$omision == "si", ]
  mg <- interna("marcogeo_ediciones")()
  mg <- mg[mg$omision == "si", ]
  archivos <- registro$archivos
  # De cada tabla del Censo Agropecuario, el juego de cuadros y de donde se lee
  geol <- registro$geol_capas[registro$geol_capas$cobertura == "nacional", ]
  geol <- geol[order(geol$capa, geol$edicion), ]
  ca <- registro$ca_tablas
  ca$cual <- paste(
    "tabla", ca$tabla, "de ca", ca$year, ifelse(grepl("municipio", ca$niveles), "por municipio", "por entidad"),
    recycle0 = TRUE
  )
  # De cada tabla de la ENA, sus filas, de donde se lee y lo que se le corrige
  ena <- registro$ena_tablas
  ena$cual <- paste("tabla", ena$tabla, "de ena", ena$year, recycle0 = TRUE)
  celdas <- registro$ena_correcciones
  celdas <- split(
    paste(celdas$fila, celdas$columna, celdas$publicado, celdas$correcto, recycle0 = TRUE),
    paste("tabla", celdas$tabla, "de ena", celdas$year, recycle0 = TRUE)
  )
  corrige <- vapply(ena$cual, function(cual) paste(celdas[[cual]], collapse = "; "), character(1))
  # De cada tabla de la ENAPROCE, lo que pone en `DESCRIPCION` y en `ANIO`, y las cifras que corrige
  enaproce <- registro$enaproce_cuadros
  enaproce$cual <- paste("tabla", enaproce$tabla, "de enaproce", enaproce$year, enaproce$grupo, recycle0 = TRUE)
  cifras <- registro$enaproce_correcciones
  cifras <- split(
    paste(cifras$entidad, cifras$variable, cifras$sector, cifras$publicado, cifras$correcto, recycle0 = TRUE),
    paste("tabla", cifras$tabla, "de enaproce", cifras$year, "mipymes", recycle0 = TRUE)
  )
  corrige_enaproce <- vapply(enaproce$cual, function(cual) paste(cifras[[cual]], collapse = "; "), character(1))
  list(
    bases = stats::setNames(
      paste(bases$descripcion, bases$tablas, bases$cobertura, bases$formato, sep = " | "), claves
    ),
    ca = stats::setNames(
      paste(ca$niveles, ca$total, ca$archivo, ca$tabulado, ca$identificacion, ca$columnas, recycle0 = TRUE), ca$cual
    ),
    ena = stats::setNames(
      paste(ena$archivo, ena$filtro, ena$entidad, ena$tabulado, ena$celdas, corrige, recycle0 = TRUE), ena$cual
    ),
    enaproce = stats::setNames(
      paste(enaproce$titulo, enaproce$anios, corrige_enaproce, recycle0 = TRUE), enaproce$cual
    ),
    omision = stats::setNames(
      c(tablas, ce$base, denue$clave, geol$clave[!duplicated(geol$capa)], mg$clave),
      c(
        paste("tabla de", claves), paste("edicion de ce", ce$year), paste("edicion del DENUE de", denue$year, recycle0 = TRUE),
        paste("edicion de sig_geol", geol$capa[!duplicated(geol$capa)], recycle0 = TRUE),
        paste("edicion de sig_mg", mg$year)
      )
    ),
    urls = stats::setNames(
      c(
        archivos$url, ca$tabulado, ena$tabulado, registro$cem_archivos$ruta, registro$dcah_archivos$ruta, geol$ruta,
        registro$geol_cartas$ruta, registro$mg_productos$ruta, registro$rnc_productos$ruta, registro$suelos_capas$ruta,
        registro$topo_productos$ruta, registro$topo_entidades$ruta, registro$usyv_productos$ruta
      ),
      c(
        paste(archivos$proyecto, archivos$edicion, archivos$id_archivo, archivos$titulo, archivos$formato),
        # recycle0: el registro anterior puede no tener todavia estas tablas
        paste("tabulado de la", c(ca$cual, ena$cual), recycle0 = TRUE),
        paste(
          "sig_cem", registro$cem_archivos$year, registro$cem_archivos$resolucion, registro$cem_archivos$entidad,
          registro$cem_archivos$parte, recycle0 = TRUE
        ),
        paste("sig_dcah", registro$dcah_archivos$year, registro$dcah_archivos$entidad, recycle0 = TRUE),
        paste("sig_geol", geol$capa, geol$edicion, recycle0 = TRUE),
        paste("sig_geol, carta", registro$geol_cartas$carta, recycle0 = TRUE),
        paste("sig_mg", registro$mg_productos$clave), paste("sig_rnc", registro$rnc_productos$clave),
        paste("sig_suelos", registro$suelos_capas$year, registro$suelos_capas$capa, recycle0 = TRUE),
        paste("sig_topo", registro$topo_productos$year, registro$topo_productos$escala, recycle0 = TRUE),
        paste("sig_topo", registro$topo_entidades$year, "entidad", registro$topo_entidades$entidad, recycle0 = TRUE),
        paste("sig_usyv", registro$usyv_productos$clave)
      )
    )
  )
}
ahora <- ofrece(nuevo)
message("Registro del ", fecha, ": ", length(ahora$bases), " bases de datos y ", nrow(nuevo$archivos), " archivos.")
if (is.null(anterior)) {
  message("No hay un registro anterior con el que se pueda comparar.")
} else {
  antes <- ofrece(anterior)
  listar <- function(titulo, elementos) {
    message(titulo, ": ", length(elementos))
    if (length(elementos) > 0) {
      message(paste0("  ", utils::head(elementos, 200), collapse = "\n"))
    }
  }
  # Elementos con el mismo nombre y otro valor
  distintos <- function(parte) {
    comunes <- intersect(names(antes[[parte]]), names(ahora[[parte]]))
    comunes[!mapply(identical, unname(antes[[parte]][comunes]), unname(ahora[[parte]][comunes]))]
  }
  de_menos <- function(parte) setdiff(names(antes[[parte]]), names(ahora[[parte]]))
  bajas <- c(de_menos("bases"), de_menos("ca"), de_menos("ena"), de_menos("enaproce"))
  omisiones <- distintos("omision")
  message("Comparado con el registro del ", attr(anterior, "generado"), ":")
  listar("Bases de datos que se agregan", setdiff(names(ahora$bases), names(antes$bases)))
  listar("Bases de datos que desaparecen", bajas)
  listar("Bases de datos con otra descripcion, otras tablas, otra cobertura u otro formato", distintos("bases"))
  message("Tablas del Censo Agropecuario que se agregan: ", length(setdiff(names(ahora$ca), names(antes$ca))))
  listar("Tablas del Censo Agropecuario que se leen de otro archivo o con otras columnas", distintos("ca"))
  message("Tablas de la ENA que se agregan: ", length(setdiff(names(ahora$ena), names(antes$ena))))
  listar("Tablas de la ENA que se leen de otras filas o de otro archivo, o que se corrigen distinto", distintos("ena"))
  message("Tablas de la ENAPROCE que se agregan: ", length(setdiff(names(ahora$enaproce), names(antes$enaproce))))
  listar("Tablas de la ENAPROCE con otro titulo u otros años, o que se corrigen distinto", distintos("enaproce"))
  listar("Lo que se descarga por omision y cambia", omisiones)
  listar("Archivos que cambian de direccion", distintos("urls"))
  if (length(bajas) + length(omisiones) > 0 && !permitir_cambios) {
    terminar(
      "Con el registro nuevo desaparecerian ", length(bajas), " bases de datos o tablas y cambiaria lo que se descarga por ",
      "omision en ", length(omisiones), ". Revisa los CSV; si es correcto, corre el script con --permitir-cambios."
    )
  }
}

# Archivos ---------------------------------------------------------------------------

dir.create(dirname(archivo_json), recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(nuevo_json, archivo_json, overwrite = TRUE))
registro_interno <- nuevo
# Lo que ca() necesita y solo cambiaria con sus archivos: no se consulta en linea
ca_interno <- lapply(
  c(municipios = "ca_municipios", diccionario = "ca_diccionario", notas = "ca_notas"),
  function(nombre) interna("registro_tipificar")(leer_csv(nombre))
)
# Las notas al pie de los tabulados de la ENA, que los datos abiertos no traen
ena_interno <- list(notas = interna("registro_tipificar")(leer_csv("ena_notas")))
# Las palabras de sig_geol(): si cambiaran con el registro, cambiaria lo que ya devolvia una llamada
geol_interno <- list(palabras = leer_csv("geol_palabras")[c("palabra", "salvo", "signos", "corte")])
save(registro_interno, ca_interno, ena_interno, geol_interno, file = "R/sysdata.rda", compress = "xz", version = 2)
message(
  "Escritos ", archivo_json, " (", round(file.size(archivo_json) / 1024), " KB) y R/sysdata.rda (",
  round(file.size("R/sysdata.rda") / 1024), " KB)."
)
