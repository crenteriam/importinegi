# Genera los archivos de muestra con los que se prueba sig_usyv() sin conexion
# (tests/testthat/fixtures/usyv).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_usyv.R
#
# Requiere el paquete sf y el programa zip.
#
# Los datos son inventados: unos cuantos poligonos, puntos y lineas por capa. Lo
# que imitan es la forma de los productos de Uso del Suelo y Vegetacion, que se
# reviso el 20 de diciembre de 2026 en el indice de los zip del INEGI, en el
# encabezado de los 63 DBF, en su texto y en sus archivos .prj y .cpg, sin
# descargar los productos (claude/investigacion-usyv.md): carpetas y nombres de
# los archivos, nombres de las columnas principales, paginas de codigos y marcas
# de dato faltante. Los .prj son, letra por letra, los del INEGI (leidos en las 62
# capas el 24 de diciembre de 2026).
#
# Productos (producto_<archivo del INEGI>):
#
#   702825007020_s  Serie I. Solo la vegetacion. El DBF no declara pagina de
#                   codigos y su texto es ASCII. El .prj es un texto de PROJ y no
#                   WKT: sf no lo reconoce.
#   702825007021_s  Serie II. Cinco capas, con el .prj de la serie I. Los cultivos
#                   y las especies estan en Latin-1 (pagina 0x57). El zip trae
#                   metadatos con un nombre que no es UTF-8.
#   702825007022_s  Serie III. Cada capa en su carpeta. La cobertura arborea tiene
#                   dos campos con el mismo nombre, y la erosion solo existe en
#                   esta serie. En las especies, dos puntos tienen -Inf en lugar
#                   de coordenadas y, en el nomadismo, los campos numericos
#                   llevan coma decimal (revisado el 25 de diciembre de 2026).
#                   Paginas de codigos 0x57 y 0x59.
#   702825007023_s  Serie IV. El DBF declara la pagina de codigos 0x14, de DOS,
#                   pero su texto es ASCII. La capa de actividades pecuarias tiene
#                   el campo LOGITUD.
#   702825007024_s  Serie V. Texto en Latin-1 con la pagina 0x59.
#   889463598459_s  Serie VI. Capa union y capas por tema, con .cpg en UTF-8. Entre
#                   los archivos de la union hay otros que no se usan (.sbn, .sbx
#                   y .shp.xml): la capa no ocupa un solo tramo del zip.
#   889463842781_s  Serie VII. Una sola capa, con la proyeccion de Albers y un
#                   datum desconocido.
#   794551207529_s  Serie VIII. Una sola capa, con la proyeccion de Albers y datum
#                   ITRF92. Nombres de columna mezclados y la marca "No
#                   aplicable" en casi todos los campos.
#
# Otros:
#
#   api_productos.json  Respuesta del servicio de productos del INEGI al programa
#                       de Uso del Suelo y Vegetacion: los nueve productos de las
#                       series (la VI tiene dos), la vegetacion primaria y dos de
#                       los 608 mapas municipales. El servidor de las pruebas la
#                       entrega por paginas, como el del INEGI.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Este script requiere el paquete sf.")
}
destino <- file.path("tests", "testthat", "fixtures", "usyv")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")

# Proyecciones ------------------------------------------------------------------------

proyectada <- function(nombre, geograficas, datum, esferoide, proyeccion, parametros = identity) {
  parametro <- function(nombre, valor) paste0('PARAMETER["', parametros(nombre), '",', valor, "]")
  paste0(
    'PROJCS["', nombre, '",GEOGCS["', geograficas, '",DATUM["', datum, '",SPHEROID["', esferoide,
    '",6378137.0,298.257222101]],PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]],PROJECTION["', proyeccion,
    '"],', parametro("False_Easting", "2500000.0"), ",", parametro("False_Northing", "0.0"), ",",
    parametro("Central_Meridian", "-102.0"), ",", parametro("Standard_Parallel_1", "17.5"), ",",
    parametro("Standard_Parallel_2", "29.5"), ",", parametro("Latitude_Of_Origin", "12.0"), ',UNIT["Meter",1.0]]'
  )
}
prj <- list(
  # Series I y II: un parametro por linea
  texto_proj = "+proj=lcc\n+ellps=GRS80\n+lat_0=12\n+lon_0=-102\n+lat_1=17.5\n+lat_2=29.5\n+x_0=2500000\n",
  # Series III a VI. La escritura con los parametros en minusculas es la de dos
  # capas de la serie VI (el aspecto de matorral y la cobertura arborea); aqui la
  # lleva la vegetacion
  lambert = proyectada(
    "ITRF_1992_Lambert_Conformal_Conic", "GCS_ITRF_1992", "D_ITRF_1992", "GRS_1980", "Lambert_Conformal_Conic"
  ),
  lambert_b = proyectada(
    "ITRF_1992_Lambert_Conformal_Conic", "GCS_ITRF_1992", "D_ITRF_1992", "GRS_1980", "Lambert_Conformal_Conic", tolower
  ),
  # Serie VII
  albers_sin_datum = proyectada(
    "Albers_Conic_Equal_Area", "GCS_GRS_1980_IUGG_1980", "D_unknown", "GRS80", "Albers", tolower
  ),
  # Serie VIII: solo dos parametros en minusculas
  albers = proyectada(
    "Albers_Equal_Area_ITRF92", "GCS_ITRF_1992", "D_ITRF_1992", "GRS_1980", "Albers",
    function(nombre) if (nombre %in% c("Central_Meridian", "Latitude_Of_Origin")) tolower(nombre) else nombre
  )
)

# Geometrias inventadas, en metros -----------------------------------------------------

cuadros <- function(n, lado = 20000) {
  lapply(seq_len(n), function(i) {
    x <- 2400000 + (i - 1) * lado
    y <- 1100000
    sf::st_polygon(list(rbind(c(x, y), c(x + lado, y), c(x + lado, y + lado), c(x, y + lado), c(x, y))))
  })
}
puntos <- function(n) {
  lapply(seq_len(n), function(i) sf::st_point(c(2400000 + i * 5000, 1110000)))
}
lineas <- function(n) {
  lapply(seq_len(n), function(i) sf::st_linestring(rbind(c(2400000 + i * 5000, 1100000), c(2400000 + i * 5000, 1115000))))
}
capa <- function(atributos, geometrias) {
  sf::st_sf(atributos, geometry = sf::st_sfc(geometrias), stringsAsFactors = FALSE)
}

# Escritura ------------------------------------------------------------------------------

temporal <- function() {
  carpeta <- tempfile("muestra_usyv_")
  dir.create(carpeta)
  carpeta
}

# Escribe un shapefile en `carpeta`. `pagina` es el byte de pagina de codigos del
# encabezado del DBF (0 = no declara ninguna).
escribir_capa <- function(carpeta, nombre, datos, proyeccion, codificacion = "UTF-8", cpg = NULL, pagina = 0) {
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  base <- file.path(carpeta, nombre)
  # sf avisa que la capa no tiene proyeccion: el .prj se escribe despues
  suppressMessages(
    sf::st_write(datos, paste0(base, ".shp"), quiet = TRUE, layer_options = paste0("ENCODING=", codificacion))
  )
  unlink(paste0(base, c(".prj", ".cpg")))
  cat(proyeccion, file = paste0(base, ".prj"))
  if (!is.null(cpg)) {
    cat(cpg, file = paste0(base, ".cpg"))
  }
  escribir_bytes(paste0(base, ".dbf"), 29, as.raw(pagina))
  invisible(base)
}
escribir_bytes <- function(archivo, posicion, bytes) {
  conexion <- file(archivo, open = "r+b")
  on.exit(close(conexion))
  seek(conexion, where = posicion, rw = "write")
  writeBin(bytes, conexion)
  invisible(archivo)
}
# Cambia en el encabezado de un DBF el nombre de su campo numero `campo`.
renombrar_campo <- function(dbf, campo, nombre) {
  bytes <- c(charToRaw(nombre), raw(11 - nchar(nombre)))
  escribir_bytes(dbf, 32 * campo, bytes)
}
# Declara como numerico, con tres decimales, el campo numero `campo` de un DBF. sf
# no escribe numeros con coma decimal: se escriben como texto y se cambia su tipo.
declarar_numerico <- function(dbf, campo) {
  escribir_bytes(dbf, 32 * campo + 11, charToRaw("N"))
  escribir_bytes(dbf, 32 * campo + 17, as.raw(3))
}
comprimir <- function(carpeta, producto, archivos = sort(list.files(carpeta, recursive = TRUE))) {
  zip <- file.path(destino, paste0("producto_", producto, "_s.zip"))
  unlink(zip)
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(zip, archivos, flags = "-9Xq")
  invisible(zip)
}
metadatos <- function(carpeta, serie) {
  dir.create(file.path(carpeta, "metadatos"), showWarnings = FALSE)
  writeLines(paste("Muestra inventada. Serie", serie), file.path(carpeta, "metadatos", "metadatos.txt"))
}

# Capas ------------------------------------------------------------------------------------

# Vegetacion de las series I y II: `ENTIDAD` es la clase del poligono
vegetacion_antigua <- function(n) {
  capa(
    data.frame(
      CLAVEFOT = rep(c("BPQ", "IPT", "SBC"), length.out = n),
      ENTIDAD = rep(c("BOSQUE", "AREA AGRICOLA", "SELVA"), length.out = n),
      TIPO = rep(c("PINO-ENCINO", "RIEGO", "BAJA CADUCIFOLIA"), length.out = n),
      VEG_SEC = rep(c("NO APLICABLE", "NINGUNA", "ARBUSTIVA"), length.out = n),
      CULT_PRI = rep(c(NA, "ANUAL", NA), length.out = n), stringsAsFactors = FALSE
    ),
    cuadros(n)
  )
}
# Vegetacion de las series III a VI. `clave` es el nombre de la columna con la
# clave, que cambia.
vegetacion <- function(n, clave = "CLAVE", tipo = c("Bosque de pino", "Matorral xerofilo", "Pastizal inducido")) {
  datos <- data.frame(
    CLAVE = rep(c("BP", "MX", "PI"), length.out = n),
    TIP_INFO = "Ecologica-Floristica-Fisonomica",
    TIP_ECOV = rep(c("Bosque de coniferas", "No aplicable", "NO APLICABLE"), length.out = n),
    TIP_VEG = rep(tipo, length.out = n),
    DESVEG = rep(c("Primario", "No disponible", "No aplicable"), length.out = n),
    FASE_VS = rep(c("Ninguno", "Arbustiva", "NULL"), length.out = n), stringsAsFactors = FALSE
  )
  names(datos)[1] <- clave
  capa(datos, cuadros(n))
}
# Puntos: llevan la clave de la carta 1:250 000 y sus coordenadas
sitios <- function(n, atributo, valores, longitud = "LONGITUD") {
  datos <- data.frame(
    CLAVE_CONJ = rep(c("F1411", "E1409"), length.out = n), ATRIBUTO = rep(valores, length.out = n),
    PTOVERIF = rep(c("N/A", "15"), length.out = n), LONGITUD = -102 - seq_len(n) / 10, stringsAsFactors = FALSE
  )
  names(datos)[c(2, 4)] <- c(atributo, longitud)
  capa(datos, puntos(n))
}

# Serie I -----------------------------------------------------------------------------------

carpeta <- temporal()
escribir_capa(file.path(carpeta, "conjunto_de_datos"), "us250s1v_lcc", vegetacion_antigua(3), prj$texto_proj)
metadatos(carpeta, "I")
comprimir(carpeta, "702825007020")
unlink(carpeta, recursive = TRUE)

# Serie II ----------------------------------------------------------------------------------

carpeta <- temporal()
datos <- file.path(carpeta, "conjunto_de_datos")
escribir_capa(datos, "us250s2v_lcc", vegetacion_antigua(4), prj$texto_proj, pagina = 0x57)
escribir_capa(
  datos, "us250s2n_lcc",
  capa(data.frame(CLAVE = c("TN", "TX"), NOMADISMO = c("Con nomadismo", "No aplica"), stringsAsFactors = FALSE), cuadros(2)),
  prj$texto_proj, pagina = 0x57
)
escribir_capa(
  datos, "us250s2e_lcc", sitios(2, "ESPECIE", c("Encino ro\u00f1oso", "Pi\u00f1\u00f3n")), prj$texto_proj, "ISO-8859-1",
  pagina = 0x57
)
escribir_capa(
  datos, "us250s2c_lcc", sitios(3, "CULTIVO", c("Ma\u00edz", "Ca\u00f1a de az\u00facar", "Frijol")), prj$texto_proj,
  "ISO-8859-1", pagina = 0x57
)
escribir_capa(datos, "us250s2a_lcc", sitios(2, "ACTIVIDAD", c("Pecuaria", "Forestal")), prj$texto_proj, pagina = 0x57)
# El nombre de un archivo de metadatos esta en la pagina de codigos de DOS: el
# zip se escribe byte por byte
entradas <- lapply(sort(list.files(carpeta, recursive = TRUE)), function(archivo) {
  ruta <- file.path(carpeta, archivo)
  list(nombre = charToRaw(archivo), contenido = readBin(ruta, what = "raw", n = file.size(ruta)))
})
entradas <- c(list(list(nombre = bytes_dos("metadatos/informaci\u00f3n.txt"), contenido = "Muestra inventada. Serie II")), entradas)
escribir_zip_crudo("producto_702825007021_s.zip", entradas)
unlink(carpeta, recursive = TRUE)

# Serie III ---------------------------------------------------------------------------------

carpeta <- temporal()
en_carpeta <- function(nombre, datos, pagina = 0x57) {
  escribir_capa(file.path(carpeta, "shp", nombre), nombre, datos, prj$lambert, pagina = pagina)
}
en_carpeta("us250s3v", vegetacion(3), 0x59)
cobertura <- en_carpeta("us250s3d", capa(
  data.frame(
    US250S3D_ = 1:2, US250S3D_O = 11:12, US250S3D_X = 21:22, COB_ARB = c("Cerrada", "No aplicable"), stringsAsFactors = FALSE
  ),
  cuadros(2)
))
renombrar_campo(paste0(cobertura, ".dbf"), 3, "US250S3D_O")
en_carpeta("us250s3r", capa(
  data.frame(TIPO = c("Hidrica", "No aplica"), GRADO = c("Fuerte", "No aplica"), stringsAsFactors = FALSE), cuadros(2)
))
en_carpeta("us250s3a", capa(
  data.frame(CLAVE = c("MC", "MX"), ASPECTO = c("Crasicaule", "No aplicable"), stringsAsFactors = FALSE), cuadros(2)
))
en_carpeta("us250s3p", sitios(2, "GANADO", c("Bovino", "Caprino")), 0x59)
# Numeros con coma decimal, escritos como en el archivo del INEGI. El texto tambien
# puede llevar comas
nomadismo <- en_carpeta("us250s3n", capa(
  data.frame(
    AREA = c("2,08E+011", "171213,53", "10140180,"), NOMA_ID = c("2,000", "25439,000", NA),
    CLAVE = c("NA", "NNA", "AGUA"), NOMA_AGR = c("Nomadismo agricola, apreciable", "No aplicable", "No aplicable"),
    stringsAsFactors = FALSE
  ),
  cuadros(3)
))
for (campo in 1:2) {
  declarar_numerico(paste0(nomadismo, ".dbf"), campo)
}
# Dos puntos sin coordenadas validas, como en el archivo del INEGI: -Inf. GDAL no
# los escribe, asi que se cambian en el .shp (100 bytes de encabezado y 28 por
# punto; las coordenadas son los ultimos 16)
especies <- en_carpeta("us250s3e", sitios(5, "ESPECIE1", c("57.6", "73", "242.2", "272.37", "3")))
for (punto in 3:4) {
  escribir_bytes(paste0(especies, ".shp"), 100 + 28 * punto - 16, writeBin(c(-Inf, -Inf), raw(), endian = "little"))
}
en_carpeta("us250s3l", capa(data.frame(CLAVE_CONJ = "F1411", TIPO = c("Manglar", "Galeria"), stringsAsFactors = FALSE), lineas(2)))
metadatos(carpeta, "III")
comprimir(carpeta, "702825007022")
unlink(carpeta, recursive = TRUE)

# Serie IV ----------------------------------------------------------------------------------

carpeta <- temporal()
escribir_capa(file.path(carpeta, "shape", "us250s4v"), "us250s4v", vegetacion(3, "CVE_V"), prj$lambert, pagina = 0x14)
escribir_capa(
  file.path(carpeta, "shape", "us250s4p"), "us250s4p", sitios(2, "GANADO", c("Bovino", "Ovino"), "LOGITUD"), prj$lambert,
  pagina = 0x14
)
metadatos(carpeta, "IV")
comprimir(carpeta, "702825007023")
unlink(carpeta, recursive = TRUE)

# Serie V -----------------------------------------------------------------------------------

carpeta <- temporal()
escribir_capa(
  file.path(carpeta, "conjunto_de_datos", "CAPAS", "usv250s5v"), "usv250s5v",
  vegetacion(3, tipo = c("Bosque de oyamel", "Matorral xer\u00f3filo", "Vegetaci\u00f3n hal\u00f3fila")), prj$lambert, "ISO-8859-1",
  pagina = 0x59
)
metadatos(carpeta, "V")
comprimir(carpeta, "702825007024")
unlink(carpeta, recursive = TRUE)

# Serie VI ----------------------------------------------------------------------------------

carpeta <- temporal()
datos <- file.path(carpeta, "conjunto_de_datos")
escribir_capa(
  datos, "usv250s6_union",
  capa(
    data.frame(
      OBJECTID = 1:4, CVE_UNION = c("BP", "VSa/BP", "TA", "AH"),
      DESCRIPCIO = c(
        "Bosque de pino", "Vegetaci\u00f3n secundaria arbustiva de bosque de pino", "Agricultura de temporal anual",
        "Asentamientos humanos"
      ),
      stringsAsFactors = FALSE
    ),
    cuadros(4)
  ),
  prj$lambert, cpg = "UTF-8"
)
# Archivos del producto que no se descargan
writeBin(as.raw(1:16), file.path(datos, "usv250s6_union.sbn"))
writeBin(as.raw(1:16), file.path(datos, "usv250s6_union.sbx"))
writeLines("<metadata>Muestra inventada</metadata>", file.path(datos, "usv250s6_union.shp.xml"))
escribir_capa(
  datos, "usv250s6v", vegetacion(3, tipo = c("Bosque de ay\u00edn", "Matorral xer\u00f3filo", "Pastizal")), prj$lambert_b,
  cpg = "UTF-8"
)
escribir_capa(datos, "usv250s6c", sitios(3, "Tip_pto", c("Verificaci\u00f3", "Ma\u00edz", "Caf\u00e9")), prj$lambert, cpg = "UTF-8")
metadatos(carpeta, "VI")
comprimir(carpeta, "889463598459")
unlink(carpeta, recursive = TRUE)

# Serie VII ---------------------------------------------------------------------------------

carpeta <- temporal()
escribir_capa(
  file.path(carpeta, "conjunto_de_datos"), "cdv_usuev250sVII_cnal",
  capa(
    data.frame(
      CLAVE = c("BP", "RA", "H2O"), DESCRIPCIO = c("Bosque de pino", "Agricultura de riego anual", "Cuerpo de agua"),
      stringsAsFactors = FALSE
    ),
    cuadros(3)
  ),
  prj$albers_sin_datum, cpg = "UTF-8"
)
metadatos(carpeta, "VII")
comprimir(carpeta, "889463842781")
unlink(carpeta, recursive = TRUE)

# Serie VIII --------------------------------------------------------------------------------

carpeta <- temporal()
escribir_capa(
  file.path(carpeta, "conjunto_de_datos"), "usv250s8_union",
  capa(
    data.frame(
      cve_union = c("BP", "TA", "MKX"), TIP_INFO = c("Ecol\u00f3gica", "Agr\u00edcola", "Ecol\u00f3gica"),
      Tip_Ecov = c("Bosque de con\u00edferas", "No aplicable", "Vegetaci\u00f3n hidr\u00f3fila"),
      Tip_veg = c("Bosque de pino", "No aplicable", "Mezquital"), Fase_vs = c("Ninguno", "No aplicable", "Arb\u00f3rea"),
      TIP_CUL1 = c("No aplicable", "Anual", "NO APLICABLE"), Desc_ = "No aplicable", CVE_NOM = c("N/A", "N/A", "TN"),
      Cve_Est = c("1", "N/A", "2"), Aspecto = c("No aplicable", "No aplicable", "Subinerme"), stringsAsFactors = FALSE
    ),
    cuadros(3)
  ),
  prj$albers, cpg = "UTF-8"
)
metadatos(carpeta, "VIII")
comprimir(carpeta, "794551207529")
unlink(carpeta, recursive = TRUE)

# Servicio de productos ------------------------------------------------------------------------

base <- "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/"
producto <- function(clave, titulo, edicion, ruta, peso, escala = "1:250 000", extension = "SHP", serie = "", cobertura = "") {
  list(
    key = clave, titulo = titulo, entidad = "Estados Unidos Mexicanos", edicion = edicion, escala = escala, serie = serie,
    cobertura_temp = cobertura,
    formatos = lapply(extension, function(formato) {
      list(extension = formato, siglas = "MB", peso = peso, url = list(valor = paste0(base, ruta)))
    })
  )
}
carta <- "Conjunto de datos vectoriales de la carta de Uso del suelo y vegetaci\u00f3n. Escala 1:250 000. Serie "
por_serie <- "tematicas/uso_suelo/1_250_000/serie_"
municipal <- "Mapa municipal de uso del suelo y vegetaci\u00f3n. "
servicio <- list(
  success = TRUE,
  list = list(
    columnas = list(),
    mapas = list(
      producto(
        "794551207529", "Conjunto de datos vectoriales de Uso del Suelo y Vegetaci\u00f3n. Escala 1:250 000. Serie VIII. Capa uni\u00f3n",
        2026L, "tematicas/uso_suelo/794551207529_s.zip", 589.58, serie = "VIII", cobertura = "2023"
      ),
      # La clave y la ruta de los dos mapas municipales son inventadas, y el
      # titulo de la vegetacion primaria, aproximado
      producto(
        "794551100001", paste0(municipal, "Aguascalientes, Aguascalientes"), 2025L, "mapas_municipales/794551100001.zip", 20.1,
        "1:55 000", c("GeoPDF", "GIF", "TIF")
      ),
      producto(
        "794551100002", paste0(municipal, "Colima, Colima"), 2025L, "mapas_municipales/794551100002.zip", 18.4, "1:40 000",
        c("GeoPDF", "GIF", "TIF")
      ),
      producto(
        "889463842781", "Conjunto de datos vectoriales de uso del suelo y vegetaci\u00f3n. Escala 1:250 000. Serie VII. Conjunto Nacional",
        2018L, paste0(por_serie, "VII/889463842781_s.zip"), 293.55
      ),
      producto("889463598459", paste0(carta, "VI. Conjunto Nacional"), 2017L, paste0(por_serie, "VI/889463598459_s.zip"), 1053.75),
      producto(
        "889463173359", "Conjunto de datos vectoriales de Uso del Suelo y Vegetaci\u00f3n. Escala 1:250 000. Serie VI. Capa uni\u00f3n", 2016L,
        "tematicas/uso_suelo/889463173359_s.zip", 221.96
      ),
      producto("702825007024", paste0(carta, "V. Conjunto Nacional"), 2013L, paste0(por_serie, "V/702825007024_s.zip"), 848),
      producto("702825007023", paste0(carta, "IV. Conjunto Nacional"), 2009L, paste0(por_serie, "IV/702825007023_s.zip"), 1008.58),
      producto("702825007022", paste0(carta, "III. Continuo Nacional"), 2005L, paste0(por_serie, "III/702825007022_s.zip"), 1227.59),
      # El servicio da mal el tamaño de la serie II
      producto("702825007021", paste0(carta, "II. Continuo Nacional"), 2001L, paste0(por_serie, "II/702825007021_s.zip"), 13.82),
      producto(
        "702825293246", "Conjunto de datos vectoriales de Vegetaci\u00f3n primaria. Escala 1:1 000 000", 2003L,
        "veg_prim/702825293246_s.zip", 17.41, "1:1 000 000"
      ),
      producto("702825007020", paste0(carta, "I. Continuo Nacional"), 1992L, paste0(por_serie, "I/702825007020_s.zip"), 205.72)
    )
  )
)
writeLines(
  jsonlite::toJSON(servicio, auto_unbox = TRUE, pretty = TRUE), file.path(destino, "api_productos.json"), useBytes = TRUE
)

message("Muestras de Uso del Suelo y Vegetacion en ", destino, ":")
for (archivo in sort(list.files(destino))) {
  message("  ", archivo, " (", file.size(file.path(destino, archivo)), " bytes)")
}
