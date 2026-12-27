# Genera los archivos de muestra con los que se prueba sig_dcah() sin conexion
# (tests/testthat/fixtures/dcah).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_dcah.R
#
# Requiere el paquete sf y el programa zip.
#
# Los datos son inventados: nueve asentamientos de Aguascalientes, Colima y
# Nayarit. Lo que imitan es la forma de los archivos de la Delimitacion de
# Colonias y otros Asentamientos Humanos, que se reviso el 25 de diciembre de 2026
# en los archivos del INEGI (claude/investigacion-dcah.md): carpetas, nombres,
# columnas, textos de los .prj, codificacion y .cpg.
#
# Archivos (<clave>_s.zip o <clave>/<archivo del INEGI>):
#
#   794551104538  Edicion 2023. Columnas en mayusculas y texto en Latin-1. El .cpg
#                 dice "ISO 88591", con un espacio. La capa de todo el pais es
#                 <clave>_s.zip.
#   794551132180  Edicion 2024. Como la anterior. La capa de todo el pais trae dos
#                 columnas mas, Shape_Leng y Shape_Area.
#   794551163078  Edicion 2025. Columnas en minusculas. La capa de todo el pais es
#                 00_integrado.zip y esta en UTF-8, con .cpg; las de las entidades,
#                 en Latin-1 y sin .cpg, con .sbn y .sbx. El .prj escribe la misma
#                 proyeccion con otros nombres.
#   794551207598  Edicion 2026. Columnas en minusculas y texto en UTF-8. En Colima,
#                 una CVEGEO esta repetida y otra tiene 9 digitos. Un archivo de los
#                 metadatos tiene un nombre que no es UTF-8.
#
# Todas traen un catalogo en PDF, que en los archivos del INEGI es casi todo el
# peso del zip, y codigos postales "00000". Colima tiene un asentamiento con dos
# partes; Nayarit, uno con un hueco y otro cuyo borde toca dos veces un punto, que
# sf no considera valido.
#
# Servicios de productos del INEGI:
#
#   api_productos.json      Respuesta al programa 3374, con las cuatro ediciones.
#   api_ficha_<clave>.json  Ficha de cada edicion, reducida a las entidades que
#                           tienen muestra. Los archivos de las entidades estan
#                           dentro ("hijos") del de todo el pais.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Este script requiere el paquete sf.")
}
destino <- file.path("tests", "testthat", "fixtures", "dcah")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")
set.seed(2026)

claves <- c("2023" = "794551104538", "2024" = "794551132180", "2025" = "794551163078", "2026" = "794551207598")
archivos <- c(
  "00" = "00_integrado.zip", "01" = "01_aguascalientes.zip", "06" = "06_colima.zip", "18" = "18_nayarit.zip"
)

# Proyecciones ------------------------------------------------------------------------

proyectada <- function(nombre, geograficas, datum) {
  paste0(
    'PROJCS["', nombre, '",GEOGCS["', geograficas, '",DATUM["', datum, '",',
    'SPHEROID["GRS_1980",6378137.0,298.257222101]],PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]],',
    'PROJECTION["Lambert_Conformal_Conic"],',
    'PARAMETER["False_Easting",2500000.0],PARAMETER["False_Northing",0.0],PARAMETER["Central_Meridian",-102.0],',
    'PARAMETER["Standard_Parallel_1",17.5],PARAMETER["Standard_Parallel_2",29.5],PARAMETER["Latitude_Of_Origin",12.0],',
    'UNIT["Meter",1.0]]'
  )
}
prj <- c(
  "2023" = proyectada("MEXICO_ITRF_2008_LCC", "GCS_ITRF_2008", "D_ITRF_2008"),
  "2024" = proyectada("MEXICO_ITRF_2008_LCC", "MEXICO_ITRF_2008", "D_ITRF_2008"),
  "2025" = proyectada("Mexico_ITRF2008_LCC", "GCS_Mexico_ITRF2008", "D_Mexico_ITRF2008"),
  "2026" = proyectada("MEXICO_ITRF_2008_LCC", "MEXICO_ITRF_2008", "D_ITRF_2008")
)

# Asentamientos ------------------------------------------------------------------------

cuadro <- function(x, y, lado = 400) rbind(c(x, y), c(x, y + lado), c(x + lado, y + lado), c(x + lado, y), c(x, y))
geometrias <- list(
  "01" = sf::st_sfc(lapply(0:3, function(i) sf::st_polygon(list(cuadro(2460000 + i * 500, 1090000))))),
  "06" = sf::st_sfc(
    sf::st_multipolygon(list(list(cuadro(2300000, 780000)), list(cuadro(2300600, 780000)))),
    sf::st_polygon(list(cuadro(2301200, 780000))), sf::st_polygon(list(cuadro(2301700, 780000)))
  ),
  "18" = sf::st_sfc(
    sf::st_polygon(list(cuadro(2190000, 1100000), cuadro(2190100, 1100100, 100)[5:1, ])),
    sf::st_polygon(list(rbind(
      c(2191000, 1100000), c(2191000, 1100400), c(2191200, 1100200), c(2191400, 1100400), c(2191400, 1100000),
      c(2191200, 1100200), c(2191000, 1100000)
    )))
  )
)
atributos <- list(
  "01" = tabla(
    CVE_MUN = c("001", "001", "003", "001"), CVE_LOC = c("0001", "0001", "0001", "0291"),
    CVE_ASEN = c("0001", "0002", "0001", "0001"), CP = c("20000", "00000", "20800", "00000"),
    FECHA_ACT = c("11/2020", "11/2023", "11/2022", "11/2021"),
    INSTITUCIO = c(
      "Instituto Municipal de Planeaci\u00f3n", "Instituto Municipal de Planeaci\u00f3n", "Obras P\u00fablicas",
      "Obras P\u00fablicas"
    ),
    NOM_ASEN = c("El Pe\u00f1\u00f3n", "San Jos\u00e9", "Centro", "Ninguno"),
    TIPO = c("Colonia", "Fraccionamiento", "Barrio", "Ninguno")
  ),
  "06" = tabla(
    CVE_MUN = c("002", "002", "009"), CVE_LOC = "0001", CVE_ASEN = c("0010", "0011", "0001"),
    CP = c("28000", "00000", "28100"), FECHA_ACT = c("11/2021", "11/2023", "11/2023"),
    INSTITUCIO = "Direcci\u00f3n de Desarrollo Urbano",
    NOM_ASEN = c("Las V\u00edboras", "Las V\u00edboras", "Tecom\u00e1n"), TIPO = c("Colonia", "Colonia", "Secci\u00f3n")
  ),
  "18" = tabla(
    CVE_MUN = "017", CVE_LOC = "0001", CVE_ASEN = c("0001", "0002"), CP = c("63000", "63010"), FECHA_ACT = "11/2022",
    INSTITUCIO = "Catastro", NOM_ASEN = c("Moctezuma", "Nu\u00f1ez"), TIPO = c("Colonia", "Exhacienda")
  )
)

# Una capa, con las entidades indicadas y la forma de su edicion.
capa <- function(year, entidades) {
  partes <- lapply(entidades, function(entidad) {
    datos <- cbind(CVE_ENT = entidad, atributos[[entidad]], stringsAsFactors = FALSE)
    datos <- cbind(CVEGEO = with(datos, paste0(CVE_ENT, CVE_MUN, CVE_LOC, CVE_ASEN)), datos, stringsAsFactors = FALSE)
    if (year == "2026" && entidad == "06") {
      datos$CVEGEO[2:3] <- c("0600200010010", "060090001")
    }
    sf::st_sf(datos, geometry = sf::st_cast(geometrias[[entidad]], "MULTIPOLYGON"), crs = 6372)
  })
  datos <- do.call(rbind, partes)
  if (year %in% c("2023", "2024")) {
    for (columna in c("INSTITUCIO", "NOM_ASEN", "TIPO")) datos[[columna]] <- toupper(datos[[columna]])
  } else if (year == "2025") {
    datos$TIPO <- toupper(datos$TIPO)
  }
  if (year == "2024" && length(entidades) > 1) {
    datos$Shape_Leng <- as.numeric(sf::st_length(sf::st_boundary(sf::st_geometry(datos))))
    datos$Shape_Area <- as.numeric(sf::st_area(sf::st_geometry(datos)))
  }
  if (year %in% c("2025", "2026")) {
    propias <- names(datos) != "geometry"
    names(datos)[propias] <- tolower(names(datos)[propias])
  }
  datos
}

# Archivos -------------------------------------------------------------------------------

# Escribe el zip de una entidad, o el de todo el pais ("00").
escribir <- function(year, entidad) {
  nacional <- entidad == "00"
  carpeta <- tempfile("dcah_")
  for (sub in c("catalogos", "conjunto_de_datos", "metadatos")) dir.create(file.path(carpeta, sub), recursive = TRUE)
  nombre <- file.path(carpeta, "conjunto_de_datos", paste0(entidad, "as"))
  latin1 <- year %in% c("2023", "2024") || (year == "2025" && !nacional)
  suppressWarnings(sf::st_write(
    capa(year, if (nacional) c("01", "06", "18") else entidad), paste0(nombre, ".shp"), quiet = TRUE,
    layer_options = paste0("ENCODING=", if (latin1) "ISO-8859-1" else "UTF-8")
  ))
  # El DBF del INEGI no declara la pagina de codigos (byte 29, en cero)
  bytes <- readBin(paste0(nombre, ".dbf"), "raw", 1e7)
  bytes[30] <- as.raw(0)
  writeBin(bytes, paste0(nombre, ".dbf"))
  cat(prj[[year]], file = paste0(nombre, ".prj"))
  unlink(paste0(nombre, ".cpg"))
  if (year == "2025" && !nacional) {
    writeBin(as.raw(1:100), paste0(nombre, ".sbn"))
    writeBin(as.raw(1:50), paste0(nombre, ".sbx"))
  } else {
    cat(if (latin1) "ISO 88591" else "UTF-8", file = paste0(nombre, ".cpg"))
  }
  # Bytes que no se comprimen, en el lugar del catalogo
  writeBin(as.raw(sample(0:255, 5000, TRUE)), file.path(carpeta, "catalogos", "asentamientos_humanos.pdf"))
  cat("CVEGEO,CVE_ENT\n", file = file.path(carpeta, "catalogos", "asentamientos_humanos.csv"))
  metadatos <- if (year == "2026") "metadato_dcah_2026_15_m~xico.txt" else "metadatos.txt"
  cat("Metadatos\n", file = file.path(carpeta, "metadatos", metadatos))
  archivo <- if (nacional && year < "2025") {
    file.path(destino, paste0(claves[[year]], "_s.zip"))
  } else {
    dir.create(file.path(destino, claves[[year]]), showWarnings = FALSE)
    file.path(destino, claves[[year]], archivos[[entidad]])
  }
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(archivo, c("catalogos", "conjunto_de_datos", "metadatos"), flags = "-r9Xq")
  if (year == "2026") {
    # La "e" con acento, en una pagina de codigos de DOS (0x82)
    bytes <- readBin(archivo, "raw", 1e7)
    n <- length(bytes)
    es <- function(desde, letra) bytes[desde:(n - 3 + desde)] == charToRaw(letra)
    donde <- which(es(1, "m") & es(2, "~") & es(3, "x")) + 1
    stopifnot(length(donde) == 2)
    bytes[donde] <- as.raw(0x82)
    writeBin(bytes, archivo)
  }
  invisible(archivo)
}
for (year in names(claves)) {
  for (entidad in names(archivos)) escribir(year, entidad)
}

# Servicios de productos ---------------------------------------------------------------------

rutas <- "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/delimitaciones/"
titulos <- paste("Delimitaci\u00f3n de colonias y otros asentamientos humanos", names(claves))
escribir_json <- function(contenido, nombre) {
  writeLines(
    jsonlite::toJSON(contenido, auto_unbox = TRUE, pretty = TRUE, null = "null"), file.path(destino, nombre),
    useBytes = TRUE
  )
}

# El servicio entrega primero la edicion mas reciente. El catalogo le da a la de
# 2023 el año en que se publico
pesos <- list(
  "2023" = c("_s" = 59.2, "01" = 26.8, "06" = 25.8, "18" = 26.2),
  "2024" = c("_s" = 68.2, "01" = 28.6, "06" = 27.7, "18" = 28.4),
  "2025" = c("_s" = 530, "01" = 15.1, "06" = 14.3, "18" = 14.9, "00" = 51.5),
  "2026" = c("_s" = 411, "01" = 11.3, "06" = 10.5, "18" = 11, "00" = 51)
)
ediciones <- c("2023" = 2024L, "2024" = 2024L, "2025" = 2025L, "2026" = 2026L)
mapas <- lapply(rev(seq_along(claves)), function(i) {
  list(
    key = claves[[i]], titulo = titulos[i], entidad = "Estados Unidos Mexicanos", edicion = ediciones[[i]], escala = "",
    formatos = list(list(
      extension = "SHP", siglas = "MB", peso = pesos[[i]][["_s"]],
      url = list(valor = paste0(rutas, claves[[i]], "_s.zip"))
    ))
  )
})
escribir_json(list(success = TRUE, list = list(columnas = list(), mapas = mapas)), "api_productos.json")

for (i in seq_along(claves)) {
  year <- names(claves)[i]
  archivo <- function(nivel, orden, descripcion, ruta, peso, padre = FALSE, hijos = NULL) {
    c(
      list(
        nivel = nivel, orden = orden, descrip = descripcion, url = paste0(rutas, ruta), img = "",
        imgns = if (grepl("documentos", ruta)) "/img/ico/ico_zip.png" else "/img/ico/ico_shp.png", peso = peso,
        unidad = "MB", padre = padre, absoluto = ""
      ),
      list(hijos = hijos)
    )
  }
  hijo <- function(orden, descripcion, nombre, peso) {
    archivo(2, orden, descripcion, paste0(claves[[i]], "/", nombre), peso)
  }
  hijos <- list(
    hijo(2, "Aguascalientes", archivos[["01"]], pesos[[i]][["01"]]),
    hijo(7, "Colima", archivos[["06"]], pesos[[i]][["06"]]),
    hijo(19, "Nayarit", archivos[["18"]], pesos[[i]][["18"]])
  )
  # Desde 2025, <clave>_s.zip es un paquete con todos los demas archivos, y la capa
  # de todo el pais es otro archivo
  if (year >= "2025") {
    hijos <- c(hijos, list(hijo(34, "Integrado", archivos[["00"]], pesos[[i]][["00"]])))
  }
  hijos <- c(hijos, list(hijo(35, if (year == "2023") "Anexo documentos" else "Documentos", "documentos.zip", 1.6)))
  nacional <- archivo(1, 1, "Nacional", paste0(claves[[i]], "_s.zip"), pesos[[i]][["_s"]], padre = TRUE, hijos = hijos)
  escribir_json(
    list(success = TRUE, info = list(generales = list(titulo = titulos[i]), multiarchivos = list(nacional))),
    paste0("api_ficha_", claves[[i]], ".json")
  )
}

message("Muestras en ", destino, ":")
muestras <- list.files(destino, recursive = TRUE)
message(paste0("  ", muestras, "  ", file.size(file.path(destino, muestras)), collapse = "\n"))
