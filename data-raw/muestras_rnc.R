# Genera los archivos de muestra con los que se prueba sig_rnc() sin conexion
# (tests/testthat/fixtures/rnc).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_rnc.R
#
# Requiere el paquete sf y el programa zip.
#
# Los datos son inventados: unos cuantos puntos y lineas por capa. Lo que imitan
# es la forma de los productos de la Red Nacional de Caminos, que se reviso el
# 28 de noviembre de 2026 en el indice de los 12 zip del INEGI, en el encabezado
# de sus DBF, en sus archivos .prj y .cpg y en el esquema del GeoPackage de
# 2025, sin descargar los productos. El texto de cada .prj es el de un archivo
# real del INEGI.
#
# Productos (producto_<archivo del INEGI>):
#
#   702825278724_s    2014. Las capas estan en dos carpetas: los mapas en
#                     "producto/información espacial/", con el nombre en la
#                     pagina de codigos de DOS, y las tablas en
#                     "producto/tablas/". Los archivos de una misma capa tienen
#                     mayusculas distintas ("Red_Vial.shp" con "red_vial.dbf").
#                     Sin .cpg; el DBF declara la pagina de codigos de Windows.
#                     Los puentes tienen coordenada Z.
#   702825219000_s    2016. Las capas estan en un zip guardado sin comprimir
#                     dentro del producto.
#   889463171836_s    2017. Entre los archivos de una capa hay otros que no se
#                     usan (.sbn, .sbx, .shp.xml): la capa no ocupa un solo
#                     tramo del zip.
#   794551132166_s    2024. Con .cpg en UTF-8, guardado sin comprimir. Las
#                     tablas no declaran pagina de codigos. La red vial trae
#                     "N/A" y los transbordadores, "N/D".
#   794551163030_gpk  2025. Un GeoPackage con todas las capas: la geometria se
#                     llama "geom", la capa de uniones se llama "union_p", el
#                     sistema de coordenadas es EPSG:6365 y las tablas son
#                     tablas de atributos.
#
# La tabla de tarifas tiene el texto en UTF-8 en todas las ediciones, aunque de
# 2014 a 2021 su DBF declare una pagina de codigos de Windows.
#
# Otros:
#
#   api_productos.json  Respuesta del servicio de productos del INEGI al
#                       programa de la Red Nacional de Caminos, con las cinco
#                       ediciones de las muestras y dos de los conjuntos de
#                       Carreteras y Vialidades Urbanas que el servicio lista
#                       con ellas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Este script requiere el paquete sf.")
}
destino <- file.path("tests", "testthat", "fixtures", "rnc")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")

# Sistema de coordenadas: texto de archivos .prj del INEGI --------------------------

prj <- list(
  # De 2014 a 2019, con un salto de linea al final
  de_2014 = paste0(
    'GEOGCS["MEXICO_ITRF_2008",DATUM["D_ITRF_2008",SPHEROID["GRS_1980",6378137.0,298.257222101]],',
    'PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433],AUTHORITY["INEGI",200008]]\r\n'
  ),
  # De 2020 a 2024
  de_2020 = paste0(
    'GEOGCS["GCS_Mexico_ITRF2008",DATUM["D_Mexico_ITRF2008",SPHEROID["GRS_1980",6378137.0,298.257222101]],',
    'PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]]'
  )
)

# Geometrias inventadas, en longitud y latitud ----------------------------------------

puntos <- function(n, z = FALSE) {
  lapply(seq_len(n), function(i) sf::st_point(c(-99 - i / 10, 19 + i / 10, if (z) 2000 + i)))
}
lineas <- function(n) {
  lapply(seq_len(n), function(i) sf::st_linestring(rbind(c(-99 - i / 10, 19), c(-99 - i / 10, 19.05))))
}
mapa <- function(atributos, geometrias) {
  sf::st_sf(atributos, geometry = sf::st_sfc(geometrias), stringsAsFactors = FALSE)
}
temporal <- function() {
  carpeta <- tempfile("muestra_rnc_")
  dir.create(carpeta)
  carpeta
}

# Escribe en el encabezado de un DBF el byte de su pagina de codigos (0 = no
# declara ninguna; 0x03 y 0x57 = Windows).
declarar_pagina <- function(dbf, pagina) {
  conexion <- file(dbf, open = "r+b")
  on.exit(close(conexion))
  seek(conexion, where = 29, rw = "write")
  writeBin(as.raw(pagina), conexion)
  invisible(dbf)
}

# Escribe un shapefile en `carpeta` y devuelve la ruta de sus archivos, con la
# extension como nombre.
#
#   proyeccion    Texto del .prj.
#   codificacion  Codificacion del texto del DBF.
#   cpg           Texto del archivo .cpg, o NULL para no incluirlo.
#   pagina        Byte de pagina de codigos del encabezado del DBF.
#   opciones      Otras opciones de GDAL para crear la capa.
escribir_capa <- function(carpeta, nombre, datos, proyeccion, codificacion = "UTF-8", cpg = "UTF-8", pagina = 0,
                          opciones = NULL) {
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  base <- file.path(carpeta, nombre)
  # sf avisa que el mapa no tiene sistema de coordenadas: el .prj se escribe despues
  suppressMessages(
    sf::st_write(
      datos, paste0(base, ".shp"), quiet = TRUE, layer_options = c(paste0("ENCODING=", codificacion), opciones)
    )
  )
  unlink(paste0(base, c(".prj", ".cpg")))
  cat(proyeccion, file = paste0(base, ".prj"))
  if (!is.null(cpg)) {
    cat(cpg, file = paste0(base, ".cpg"))
  }
  declarar_pagina(paste0(base, ".dbf"), pagina)
  archivos <- list.files(carpeta, pattern = paste0("^", nombre, "[.]"), full.names = TRUE)
  invisible(stats::setNames(archivos, tolower(tools::file_ext(archivos))))
}

# Escribe una tabla sin geometria en un DBF, con el texto en UTF-8 y la pagina
# de codigos indicada, y devuelve su ruta.
escribir_tabla <- function(carpeta, nombre, datos, pagina = 0) {
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  dbf <- file.path(carpeta, paste0(nombre, ".dbf"))
  foreign::write.dbf(datos, dbf)
  declarar_pagina(dbf, pagina)
}

# Comprime los archivos indicados de `carpeta`, en ese orden. Con
# guardar = TRUE los guarda sin comprimir.
comprimir <- function(carpeta, zip, archivos, guardar = FALSE) {
  unlink(zip)
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(zip, archivos, flags = if (guardar) "-0Xq" else "-9Xq")
  invisible(zip)
}

leer_bytes <- function(archivo) {
  readBin(archivo, what = "raw", n = file.size(archivo))
}

# Capas ---------------------------------------------------------------------------------

red_vial <- function(n, extra = NULL) {
  datos <- data.frame(
    ID_RED = seq_len(n),
    TIPO_VIAL = rep(c("Carretera", "Calle", "Camino"), length.out = n),
    NOMBRE = rep(c("M\u00e9xico - Quer\u00e9taro", "Ni\u00f1os H\u00e9roes", "N/D"), length.out = n),
    ADMINISTRA = rep(c("Federal", "N/A", "Municipal"), length.out = n),
    JURISDI = rep(c("33", "N/A", "09"), length.out = n),
    UNION_INI = seq_len(n),
    UNION_FIN = seq_len(n) + 1L,
    LONGITUD = seq_len(n) * 100.5,
    stringsAsFactors = FALSE
  )
  if (!is.null(extra)) {
    datos <- cbind(datos, extra)
  }
  mapa(datos, lineas(n))
}
puente <- function(n, z = FALSE) {
  mapa(
    data.frame(
      ID_PUENTE = seq_len(n), NOMBRE = c("R\u00edo Lerma", "El Zapote", "Ca\u00f1ada")[seq_len(n)],
      TIPO = "Puente", stringsAsFactors = FALSE
    ),
    puntos(n, z = z)
  )
}
union <- function(n) {
  mapa(data.frame(ID_UNION = seq_len(n), CALIREPR = "Aproximada", stringsAsFactors = FALSE), puntos(n))
}
transbordador <- function() {
  mapa(
    data.frame(
      ID_TRANS = 1:3, NOMBRE = c("N/D", "Tlacojalpan", "Boca del R\u00edo"), TIPO = c("Chalana", "Panga", "Panga"),
      LONGITUD = c(43.5, 120, 563), stringsAsFactors = FALSE
    ),
    lineas(3)
  )
}
localidad <- function(columna) {
  datos <- data.frame(
    ID_LOC = 1:2, NOMBRE = c("Ciudad de M\u00e9xico", "Le\u00f3n de los Aldama"), stringsAsFactors = FALSE
  )
  datos[[columna]] <- c("090150001", "110200001")
  mapa(datos, puntos(2))
}
plaza_cobro <- function() {
  mapa(
    data.frame(
      ID_PLAZA = 1:2, NOMBRE = c("Tepotzotl\u00e1n", "Palmillas"), ADMINISTRA = "CAPUFE", stringsAsFactors = FALSE
    ),
    puntos(2)
  )
}
estructura <- function() {
  mapa(data.frame(ID_ESTRUCT = 1:2, TIPO = c("Puente", "T\u00fanel"), stringsAsFactors = FALSE), puntos(2))
}
maniobra_prohibida <- function() {
  mapa(
    data.frame(
      ID_MAN = 1:2, ID_UNION = 1:2, ID_RED1 = c("000000001", "000000002"), ID_RED2 = c("000000002", "NULL"),
      stringsAsFactors = FALSE
    ),
    lineas(2)
  )
}
tarifas <- function() {
  data.frame(
    ID_PLAZA = 1:2, ID_PLAZA_E = 2:1, NOMBRE_SAL = c("Tepotzotl\u00e1n", "Torre\u00f3n"),
    NOMBRE_ENT = c("Palmillas", "N/D"), T_AUTO = c(98, 61.5), FECHA_ACT = "2024-10-01", stringsAsFactors = FALSE
  )
}
tred_localidad <- function() {
  data.frame(ID_RED = c(1L, 2L, 2L), ID_LOC = c(1L, 1L, 2L))
}
tred_sitio_de_interes <- function() {
  data.frame(ID_RED = 1:2, ID_PI = c(7L, 9L))
}

# 2014: dos carpetas, nombre en la pagina de codigos de DOS, mayusculas mezcladas ------

carpeta <- temporal()
superficie <- data.frame(DESC_SUP = c("Asfalto", "Terracer\u00eda", "N/A"), stringsAsFactors = FALSE)
vial <- escribir_capa(
  carpeta, "Red_Vial", red_vial(3, extra = superficie), prj$de_2014,
  codificacion = "ISO-8859-1", cpg = NULL, pagina = 0x03
)
# Puntos con coordenada Z
puentes <- escribir_capa(
  carpeta, "Puente", puente(3, z = TRUE), prj$de_2014, codificacion = "ISO-8859-1", cpg = NULL, pagina = 0x03,
  opciones = "SHPT=POINTZ"
)
cruces <- escribir_capa(
  carpeta, "Transbordador", transbordador(), prj$de_2014, codificacion = "ISO-8859-1", cpg = NULL, pagina = 0x03
)
tabla_tarifas <- escribir_tabla(carpeta, "Tarifas", tarifas(), pagina = 0x03)
tabla_sitios <- escribir_tabla(carpeta, "TRed_Sitio_de_Interes", tred_sitio_de_interes(), pagina = 0x03)

espacial <- function(nombre) bytes_dos(paste0("producto/informaci\u00f3n espacial/", nombre))
entrada <- function(nombre, archivo) list(nombre = nombre, contenido = leer_bytes(archivo))
escribir_zip_crudo("producto_702825278724_s.zip", list(
  list(nombre = charToRaw("producto/"), contenido = raw()),
  list(nombre = espacial(""), contenido = raw()),
  entrada(espacial("Puente.dbf"), puentes[["dbf"]]),
  entrada(espacial("Puente.prj"), puentes[["prj"]]),
  entrada(espacial("Puente.shp"), puentes[["shp"]]),
  entrada(espacial("Puente.shx"), puentes[["shx"]]),
  # El DBF en minusculas y el resto con mayusculas, como en el producto
  entrada(espacial("red_vial.dbf"), vial[["dbf"]]),
  entrada(espacial("Red_Vial.prj"), vial[["prj"]]),
  entrada(espacial("Red_Vial.shp"), vial[["shp"]]),
  entrada(espacial("Red_Vial.shx"), vial[["shx"]]),
  entrada(espacial("Transbordador.dbf"), cruces[["dbf"]]),
  entrada(espacial("Transbordador.prj"), cruces[["prj"]]),
  entrada(espacial("Transbordador.shp"), cruces[["shp"]]),
  entrada(espacial("Transbordador.shx"), cruces[["shx"]]),
  # Un archivo con el nombre de una capa que no es de la capa
  list(nombre = charToRaw("producto/metadatos/red_vial.txt"), contenido = "Metadatos de la red vial"),
  list(nombre = charToRaw("producto/tablas/"), contenido = raw()),
  entrada(charToRaw("producto/tablas/Tarifas.dbf"), tabla_tarifas),
  entrada(charToRaw("producto/tablas/TRed_Sitio_de_Interes.dbf"), tabla_sitios)
))
unlink(carpeta, recursive = TRUE)

# 2016: las capas, en un zip guardado sin comprimir dentro del producto ---------------

carpeta <- temporal()
interna <- temporal()
escribir_capa(interna, "localidad", localidad("CVE_GEO"), prj$de_2014, codificacion = "ISO-8859-1", cpg = NULL, pagina = 0x57)
escribir_capa(interna, "plaza_cobro", plaza_cobro(), prj$de_2014, codificacion = "ISO-8859-1", cpg = NULL, pagina = 0x57)
escribir_tabla(interna, "tarifas", tarifas(), pagina = 0x57)
escribir_tabla(interna, "tred_localidad", tred_localidad(), pagina = 0x57)
dir.create(file.path(carpeta, "conjunto_de_datos"))
comprimir(interna, file.path(carpeta, "conjunto_de_datos", "red_nacional_de_caminos_2016.zip"), sort(list.files(interna)))
dir.create(file.path(carpeta, "diccionario"))
writeLines("Diccionario de datos de la Red Nacional de Caminos 2016", file.path(carpeta, "diccionario", "diccionario.txt"))
# Un zip pequeño, tambien sin comprimir, que no tiene capas
otra <- temporal()
writeLines("Metadatos", file.path(otra, "metadatos.txt"))
comprimir(otra, file.path(carpeta, "metadatos.zip"), "metadatos.txt")
comprimir(
  carpeta, file.path(destino, "producto_702825219000_s.zip"),
  c("metadatos.zip", "conjunto_de_datos/red_nacional_de_caminos_2016.zip", "diccionario/diccionario.txt"),
  guardar = TRUE
)
unlink(c(carpeta, interna, otra), recursive = TRUE)

# 2017: archivos que no se usan entre los de una capa ---------------------------------

carpeta <- temporal()
datos <- file.path(carpeta, "conjunto_de_datos")
escribir_capa(datos, "estructura", estructura(), prj$de_2014, codificacion = "ISO-8859-1", cpg = NULL, pagina = 0x57)
writeBin(as.raw(rep(c(0x00, 0x27, 0x0a), 40)), file.path(datos, "estructura.sbn"))
writeBin(as.raw(rep(c(0x00, 0x27, 0x0a), 20)), file.path(datos, "estructura.sbx"))
writeLines("<metadata>Estructuras</metadata>", file.path(datos, "estructura.shp.xml"))
escribir_tabla(datos, "tred_sitio_de_interes", tred_sitio_de_interes(), pagina = 0x57)
# En orden alfabetico, como en el producto: dbf, prj, sbn, sbx, shp, shp.xml, shx
comprimir(carpeta, file.path(destino, "producto_889463171836_s.zip"), sort(list.files(carpeta, recursive = TRUE)))
unlink(carpeta, recursive = TRUE)

# 2024: .cpg en UTF-8, tablas sin pagina de codigos, "N/A" y "N/D" ---------------------

carpeta <- temporal()
datos <- file.path(carpeta, "conjunto_de_datos")
vial <- red_vial(6)
# Las marcas se reconocen sin distinguir mayusculas ni espacios; dentro de un
# texto mas largo no son una marca
vial$ADMINISTRA[5] <- " n/a "
vial$NOMBRE[6] <- "Acceso N/A"
vial$TIPO_VIAL[4] <- "NULL"
escribir_capa(datos, "red_vial", vial, prj$de_2020)
escribir_capa(datos, "puente", puente(3), prj$de_2020)
escribir_capa(datos, "union", union(4), prj$de_2020)
escribir_capa(datos, "transbordador", transbordador(), prj$de_2020)
escribir_capa(datos, "maniobra_prohibida", maniobra_prohibida(), prj$de_2020)
escribir_tabla(datos, "tarifas", tarifas())
escribir_tabla(datos, "tred_localidad", tred_localidad())
writeLines("capa,campo,cambio", file.path(datos, "bitacora_cambios.csv"))
dir.create(file.path(carpeta, "metadatos"))
writeLines("Metadatos de la Red Nacional de Caminos 2024", file.path(carpeta, "metadatos", "red_nacional_de_caminos.txt"))
comprimir(carpeta, file.path(destino, "producto_794551132166_s.zip"), sort(list.files(carpeta, recursive = TRUE)))
unlink(carpeta, recursive = TRUE)

# 2025: GeoPackage ----------------------------------------------------------------------

carpeta <- temporal()
dir.create(file.path(carpeta, "conjunto_de_datos"))
gpkg <- file.path(carpeta, "conjunto_de_datos", "rnc2025.gpkg")
capa_gpkg <- function(datos, nombre) {
  # En el GeoPackage del INEGI, la geometria se llama "geom" y el sistema de
  # coordenadas se declara con su codigo EPSG
  sf::st_geometry(datos) <- "geom"
  sf::st_crs(datos) <- 6365
  sf::st_write(datos, gpkg, layer = nombre, quiet = TRUE, append = file.exists(gpkg))
}
tabla_gpkg <- function(datos, nombre) {
  sf::st_write(datos, gpkg, layer = nombre, quiet = TRUE, append = TRUE)
}
capa_gpkg(red_vial(4), "red_vial")
capa_gpkg(union(5), "union_p")
capa_gpkg(puente(3), "puente")
capa_gpkg(localidad("CVEGEO"), "localidad")
tabla_gpkg(tarifas(), "tarifas")
tabla_gpkg(tred_localidad(), "tred_localidad")
dir.create(file.path(carpeta, "metadatos"))
writeLines("Metadatos de la Red Nacional de Caminos 2025", file.path(carpeta, "metadatos", "red_nacional_de_caminos.txt"))
comprimir(carpeta, file.path(destino, "producto_794551163030_gpk.zip"), sort(list.files(carpeta, recursive = TRUE)))
unlink(carpeta, recursive = TRUE)

# Servicio de productos ------------------------------------------------------------------

base <- "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/"
producto <- function(clave, titulo, edicion, extension, ruta, peso, escala = "") {
  list(
    key = clave, titulo = titulo, entidad = "Estados Unidos Mexicanos", edicion = edicion, escala = escala,
    formatos = list(list(extension = extension, siglas = "MB", peso = peso, url = list(valor = paste0(base, ruta))))
  )
}
servicio <- list(
  success = TRUE,
  list = list(
    columnas = list(),
    mapas = list(
      producto("794551163030", "Red Nacional de Caminos. RNC. 2025", 2025L, "GPKG", "caminos/2025/794551163030_gpk.zip", 909.54),
      producto("794551132166", "Red Nacional de Caminos. RNC. 2024", 2024L, "SHP", "caminos/2024/794551132166_s.zip", 686.52),
      producto("889463171836", "Red Nacional de Caminos. RNC. 2017", 2017L, "SHP", "caminos/2017/889463171836_s.zip", 239.86),
      producto("702825219000", "Red Nacional de Caminos. RNC. 2016", 2016L, "SHP", "caminos/2016/702825219000_s.zip", 187.54),
      producto("702825278724", "Red Nacional de Caminos. RNC. 2014", 2014L, "SHP", "caminos/702825278724_s.zip", 152.11),
      producto(
        "702825208127", "Conjunto de datos vectoriales de Carreteras y Vialidades Urbanas. Edici\u00f3n 1.0. Aguascalientes",
        2011L, "SHP", "carr_vial/Aguascalientes/702825208127_s.zip", 2.5, escala = "1:50 000"
      ),
      producto(
        "702825208158", "Conjunto de datos vectoriales de Carreteras y Vialidades Urbanas. Edici\u00f3n 1.0. Baja California Sur",
        2008L, "SHP", "carr_vial/Baja_California_Sur/702825208158_s.zip", 6.1, escala = "1:50 000"
      )
    )
  )
)
writeLines(
  jsonlite::toJSON(servicio, auto_unbox = TRUE, pretty = TRUE), file.path(destino, "api_productos.json"),
  useBytes = TRUE
)

message("Muestras de la Red Nacional de Caminos en ", destino, ":")
for (archivo in sort(list.files(destino))) {
  message("  ", archivo, " (", file.size(file.path(destino, archivo)), " bytes)")
}
