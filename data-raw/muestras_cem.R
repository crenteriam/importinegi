# Genera los archivos de muestra con los que se prueba sig_cem() sin conexion
# (tests/testthat/fixtures/cem).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_cem.R
#
# Las altitudes son inventadas: en cada resolucion, una formula del renglon y la columna,
# distinta en cada celda, para que se note si una queda en otro lugar. Lo que imitan es la
# forma de los archivos del Continuo de Elevaciones Mexicano, que se reviso el 27 de
# diciembre de 2026 en los archivos del INEGI (claude/investigacion-cem.md): nombres,
# formato, cuadriculas, coordenadas y celdas sin dato.
#
# Las entidades son la Ciudad de Mexico (09), al norte, y Morelos (17), al sur:
#
#   Version 3.0 (a 15 metros, en TIFF, y a 120, en BIL)
#       Cada entidad tiene su cuadricula, corrida una fraccion de celda de la del archivo
#       de todo el pais. En la mitad oeste de su limite falta un renglon de celdas, y en
#       la este se repite uno. La celda sin dato es 32767 a 15 metros y -32768 a 120.
#       De todo el pais, a 120 metros en un archivo y a 60 en dos partes. Colima (06), a
#       120 metros.
#   Version 4.0 (a 15 metros, en TIFF)
#       La misma cuadricula en las dos, con una franja alrededor, que comparten. El
#       nombre del raster de la Ciudad de Mexico no es UTF-8, y el de Morelos es BigTIFF.
#       Aguascalientes (01).
#   De todo el pais a 15 metros, los dos usan un metodo de compresion que R no abre: las
#   muestras solo tienen el indice.
#
#   api.json  Respuestas de los servicios de la aplicacion con que el INEGI entrega el
#             CEM, reducidas a los archivos que tienen muestra. Cada una lleva por nombre
#             la consulta: "archivo_1_120_09" es la version 1 (la 3.0), a 120 metros, en
#             la Ciudad de Mexico.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path("tests", "testthat", "fixtures", "cem")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")
set.seed(2026)

# Altitudes ----------------------------------------------------------------------------

# Altitud de una celda, segun su columna y su renglon en la zona de la muestra (desde 1)
altitud <- function(columna, renglon) 1500 + 13 * columna + 7 * renglon

# Matriz con las altitudes de una zona: un renglon por renglon y una columna por columna,
# con NA donde `dentro(columna, renglon)` es FALSE.
zona <- function(columnas, renglones, dentro = function(columna, renglon) columna > 0) {
  outer(renglones, columnas, function(renglon, columna) {
    ifelse(dentro(columna, renglon), altitud(columna, renglon), NA)
  })
}

# La Ciudad de Mexico y Morelos en la version 3.0. El limite esta en el renglon 10: al
# oeste (columnas 1 a 12) no esta en ninguna, y al este esta en las dos.
en_cdmx <- function(columna, renglon) renglon < 10 | (renglon == 10 & columna > 12)
en_morelos <- function(columna, renglon) renglon > 10 | (renglon == 10 & columna > 12)

# Coordenadas --------------------------------------------------------------------------

# Las de los TIFF, con los nombres que llevan en los archivos del INEGI: ITRF2008, sin
# codigo EPSG en la version 3.0 y con el 6365 en la 4.0
itrf2008_v3 <- list(nombre = "GCS_MEXICO_ITRF_2008", datum = "D_ITRF_2008", codigo = 32767, codigo_datum = 1061)
itrf2008_v4 <- list(nombre = "GCS_Mexico_ITRF2008", datum = "D_Mexico_ITRF2008", codigo = 6365, codigo_datum = 1120)
# El .prj de los BIL
geogcs <- function(nombre, datum) {
  paste0(
    'GEOGCS["', nombre, '",DATUM["', datum, '",SPHEROID["GRS_1980",6378137.0,298.257222101]],',
    'PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]]'
  )
}
itrf92 <- geogcs("GCS_ITRF_1992", "D_ITRF_1992")

# Archivos -----------------------------------------------------------------------------

# Bytes que no se comprimen, en el lugar de las vistas reducidas
relleno <- function(cuantos) as.raw(sample(0:255, cuantos, TRUE))
leer_bytes <- function(archivo) readBin(archivo, what = "raw", n = file.size(archivo))

# Raster en TIFF, escrito byte por byte: GDAL no guarda las coordenadas con los nombres que
# usa el INEGI. `oeste` y `norte` son la esquina superior izquierda. Con `grande`, en la
# variante para archivos de mas de 4 GB (BigTIFF).
tif <- function(altitudes, oeste, norte, celda, crs, sin_dato, grande = FALSE) {
  entero <- function(valor, bytes) as.raw((rep(valor, each = bytes) %/% 256^(seq_len(bytes) - 1)) %% 256)
  corto <- function(valor) list(tipo = 3, cuantos = length(valor), bytes = entero(valor, 2))
  largo <- function(valor) list(tipo = 4, cuantos = length(valor), bytes = entero(valor, 4))
  doble <- function(valor) list(tipo = 12, cuantos = length(valor), bytes = writeBin(valor, raw(), endian = "little"))
  letras <- function(valor) list(tipo = 2, cuantos = nchar(valor) + 1, bytes = c(charToRaw(valor), as.raw(0)))

  valores <- as.vector(t(altitudes))
  valores[is.na(valores)] <- sin_dato
  imagen <- writeBin(as.integer(valores), raw(), size = 2, endian = "little")
  cita <- paste0("GCS Name = ", crs$nombre, "|Datum = ", crs$datum, "|Ellipsoid = GRS_1980|Primem = Greenwich||")
  esri <- paste0("ESRI PE String = ", geogcs(crs$nombre, crs$datum), "|")
  # Cada clave: numero, etiqueta donde esta su valor (0, si es el ultimo numero), largo y valor
  claves <- c(
    1, 1, 0, 13, 1024, 0, 1, 2, 1025, 0, 1, 1, 2048, 0, 1, crs$codigo, 2049, 34737, nchar(cita), 0,
    2050, 0, 1, crs$codigo_datum, 2051, 0, 1, 8901, 2054, 0, 1, 9102, 2055, 34736, 1, 0, 2056, 0, 1, 7019,
    2057, 34736, 1, 1, 2059, 34736, 1, 2, 2061, 34736, 1, 3, 3073, 34737, nchar(esri), nchar(cita)
  )
  inicio <- if (grande) 16 else 8
  etiquetas <- list(
    "256" = corto(ncol(altitudes)), "257" = corto(nrow(altitudes)), "258" = corto(16), "259" = corto(1),
    "262" = corto(1), "273" = largo(inicio), "277" = corto(1), "278" = corto(nrow(altitudes)),
    "279" = largo(length(imagen)), "339" = corto(2), "33550" = doble(c(celda, celda, 0)),
    "33922" = doble(c(0, 0, 0, oeste, norte, 0)), "34735" = corto(claves),
    "34736" = doble(c(0.0174532925199433, 6378137, 298.257222101, 0)), "34737" = letras(paste0(cita, esri)),
    "42113" = letras(as.character(sin_dato))
  )
  # Los valores que no caben en su etiqueta van despues de la imagen
  hueco <- if (grande) 8 else 4
  aparte <- raw()
  indice <- raw()
  for (numero in names(etiquetas)) {
    una <- etiquetas[[numero]]
    valor <- c(una$bytes, raw(max(0, hueco - length(una$bytes))))
    if (length(una$bytes) > hueco) {
      valor <- entero(inicio + length(imagen) + length(aparte), hueco)
      aparte <- c(aparte, una$bytes)
    }
    indice <- c(indice, entero(c(as.numeric(numero), una$tipo), 2), entero(una$cuantos, hueco), valor)
  }
  donde <- entero(inicio + length(imagen) + length(aparte), hueco)
  encabezado <- if (grande) c(entero(c(43, 8, 0), 2), donde) else c(entero(42, 2), donde)
  c(
    charToRaw("II"), encabezado, imagen, aparte, entero(length(etiquetas), if (grande) 8 else 2), indice, raw(hueco)
  )
}

# Raster en BIL: el .bil y el .hdr. Las coordenadas del .hdr son las del centro de la
# primera celda.
bil <- function(altitudes, oeste, norte, celda, sin_dato) {
  valores <- t(altitudes)
  valores[is.na(valores)] <- sin_dato
  numero <- function(valor) format(valor, digits = 15)
  linea <- function(campo, valor) paste0(formatC(campo, width = -15), valor)
  encabezado <- c(
    linea("BYTEORDER", "I"), linea("LAYOUT", "BIL"), linea("NROWS", nrow(altitudes)), linea("NCOLS", ncol(altitudes)),
    linea("NBANDS", 1), linea("NBITS", 16), linea("BANDROWBYTES", 2 * ncol(altitudes)),
    linea("TOTALROWBYTES", 2 * ncol(altitudes)), linea("PIXELTYPE", "SIGNEDINT"),
    linea("ULXMAP", numero(oeste + celda / 2)), linea("ULYMAP", numero(norte - celda / 2)),
    linea("XDIM", numero(celda)), linea("YDIM", numero(celda)), linea("NODATA", sin_dato)
  )
  list(
    bil = writeBin(as.integer(valores), raw(), size = 2, endian = "little"),
    hdr = charToRaw(paste0(paste(encabezado, collapse = "\n"), "\n"))
  )
}

entrada <- function(nombre, contenido) {
  list(nombre = if (is.raw(nombre)) nombre else charToRaw(nombre), contenido = contenido)
}
texto <- function(...) charToRaw(paste0(..., "\n"))

# Zip de la version 3.0 a 15 metros
zip_tif3 <- function(nombre, raster, capa) {
  escribir_zip_crudo(nombre, list(
    entrada(paste0(raster, ".tfw"), texto("0.000138888889")), entrada(paste0(raster, ".tif"), capa),
    entrada(paste0(raster, ".tif.aux.xml"), texto("<PAMDataset/>")), entrada(paste0(raster, ".tif.ovr"), relleno(6000))
  ))
}
# Zip de la version 3.0 a 60 y a 120 metros
zip_bil <- function(nombre, raster, capa) {
  escribir_zip_crudo(nombre, list(
    entrada(paste0(raster, ".bil"), capa$bil), entrada(paste0(raster, ".bil.aux.xml"), texto("<PAMDataset/>")),
    entrada(paste0(raster, ".bil.ovr"), relleno(6000)), entrada(paste0(raster, ".bil.xml"), texto("<metadata/>")),
    entrada(paste0(raster, ".hdr"), capa$hdr), entrada(paste0(raster, ".prj"), texto(itrf92)),
    entrada(paste0(raster, ".stx"), texto("1 1500 1900"))
  ))
}
# Zip de la version 4.0
zip_tif4 <- function(nombre, raster, capa) {
  escribir_zip_crudo(nombre, list(
    entrada(c(charToRaw("conjunto_de_datos/"), raster), capa),
    entrada("metadato/continuonacional_r15_v4.txt", texto("Continuo de Elevaciones Mexicano 4.0"))
  ))
}

# Version 3.0 --------------------------------------------------------------------------

# Una entidad en la cuadricula de todo el pais, que empieza en `origen`: su primera celda
# esta en `columna` y `renglon` (desde 0) y se corre la fraccion `corre`
lugar <- function(origen, celda, columna, renglon, corre) {
  list(oeste = origen[1] + (columna + corre[1]) * celda, norte = origen[2] - (renglon + corre[2]) * celda)
}

# A 120 metros. La zona empieza en la columna 16040 y el renglon 12160 del archivo de todo
# el pais. Las fracciones son las de los archivos del INEGI.
celda120 <- 0.0011111111
origen_bil <- c(-117.124268906205, 32.7186261976845)
bil120 <- function(altitudes, columna, renglon, corre = c(0, 0)) {
  donde <- lugar(origen_bil, celda120, columna, renglon, corre)
  bil(altitudes, donde$oeste, donde$norte, celda120, -32768)
}
zip_bil(
  "CEM_V3_20170619_R120_E09.zip", "DistritoFederal15_r120m",
  bil120(zona(3:18, 1:10, en_cdmx), 16042, 12160, c(0.41, 0.351))
)
zip_bil(
  "CEM_V3_20170619_R120_E17.zip", "Morelos_r120m",
  bil120(zona(1:24, 10:20, en_morelos), 16040, 12169, c(-0.131, -0.372))
)
# Todo el pais: la zona completa, menos una esquina sin datos
en_tierra <- function(columna, renglon) !(columna < 3 & renglon < 10)
zip_bil("CEM_V3_20170619_R120_Nacional.zip", "Republica120", bil120(zona(1:24, 1:20, en_tierra), 16040, 12160))
zip_bil(
  "CEM_V3_20170619_R120_E06.zip", "Colima_r120m",
  bil120(zona(1:8, 1:6, function(columna, renglon) columna > 1), 11812, 12076, c(0.315, 0.2))
)

# A 60 metros, todo el pais, cortado en dos partes
celda60 <- 0.000555556
completo <- "completo.zip"
zip_bil(
  completo, "Republica60",
  bil(
    zona(1:30, 1:24, en_tierra), origen_bil[1] + 32080 * celda60, origen_bil[2] - 24320 * celda60, celda60, -32768
  )
)
bytes <- leer_bytes(file.path(destino, completo))
unlink(file.path(destino, completo))
corte <- floor(length(bytes) * 0.7)
writeBin(bytes[seq_len(corte)], file.path(destino, "CEM_V3_20170619_R60_Nacional.zip.001"))
writeBin(bytes[-seq_len(corte)], file.path(destino, "CEM_V3_20170619_R60_Nacional.zip.002"))

# A 15 metros
celda15 <- 0.000138888889
origen_tif <- c(-117.124338906205, 32.7186652949068)
tif15 <- function(altitudes, columna, renglon, corre) {
  donde <- lugar(origen_tif, celda15, columna, renglon, corre)
  tif(altitudes, donde$oeste, donde$norte, celda15, itrf2008_v3, 32767)
}
zip_tif3(
  "CEM_V3_20170619_R15_E09_TIF.zip", "DistritoFederal_r15m",
  tif15(zona(3:18, 1:10, en_cdmx), 128322, 97280, c(-0.2142, 0.0861))
)
zip_tif3(
  "CEM_V3_20170619_R15_E17_TIF.zip", "Morelos_r15m.tif",
  tif15(zona(1:24, 10:20, en_morelos), 128320, 97289, c(0.4582, 0.3039))
)

# Version 4.0 --------------------------------------------------------------------------

# La zona empieza en la esquina del archivo de la Ciudad de Mexico. Las dos entidades
# comparten los renglones 8 a 13. A las esquinas no llega la franja.
celda4 <- 0.00013888889
tif4 <- function(altitudes, columna, renglon, grande = FALSE) {
  tif(
    altitudes, -99.41262769778132 + columna * celda4, 19.63793929780147 - renglon * celda4, celda4, itrf2008_v4,
    -32768, grande
  )
}
zip_tif4(
  "e09_cem_r15_v4_tif.zip", bytes_dos("09_Ciuda de M\u00e9xico_r15m_v4.tif"),
  tif4(zona(3:20, 1:13, function(columna, renglon) columna + renglon > 5), 2, 0)
)
zip_tif4(
  "e17_cem_r15_v4_tif.zip", charToRaw("17_Morelos_r15m_v4.tif"),
  tif4(zona(1:24, 8:22, function(columna, renglon) columna + renglon < 45), 0, 7, grande = TRUE)
)
zip_tif4(
  "e01_cem_r15_v4_tif.zip", charToRaw("01_Aguascalientes_r15m_v4.tif"), tif4(zona(1:10, 1:8), -25272, -20640)
)

# Todo el pais a 15 metros ---------------------------------------------------------------

# R no abre estos dos archivos, que usan otro metodo de compresion: Deflate64 (9) en la
# version 4.0 y LZMA (14) en la 3.0. Las muestras solo lo declaran, en el encabezado del
# raster y en el indice, en el lugar del metodo 8.
con_metodo <- function(nombre, metodo) {
  archivo <- file.path(destino, nombre)
  bytes <- leer_bytes(archivo)
  primera <- function(tipo) {
    esperada <- as.raw(c(0x50, 0x4b, tipo))
    which(vapply(seq_len(length(bytes) - 3), function(i) identical(bytes[i:(i + 3)], esperada), logical(1)))[1]
  }
  bytes[primera(c(0x03, 0x04)) + 8] <- as.raw(metodo)
  bytes[primera(c(0x01, 0x02)) + 10] <- as.raw(metodo)
  writeBin(bytes, archivo)
}
zip_tif4("e00_cem_r15_v4_tif.zip", charToRaw("00_Continuo nacional_r15m_v4.tif"), relleno(300))
con_metodo("e00_cem_r15_v4_tif.zip", 9)
escribir_zip_crudo("CEM_V3_20170619_R15_NACIONAL_TIF.zip", list(entrada("Republica15.tif", relleno(300))))
con_metodo("CEM_V3_20170619_R15_NACIONAL_TIF.zip", 14)

# Servicios de la aplicacion --------------------------------------------------------------

aplicacion <- "https://www.inegi.org.mx/app/geo2/elevacionesmex/DownloadFile.do?"
archivo <- function(titulo, nombre, peso, tipo) {
  list(
    titulo_archivo = paste("CEM", titulo), nom_archivo = nombre, url_archivo = aplicacion, size_archivo = peso,
    tipo_archivo = tipo
  )
}
resolucion <- function(id, metros, capa) {
  list(id = id, resolucion = paste0(metros, "m"), opcion = metros, capaWCS = capa)
}
entidades <- list(
  list(clave = "00", entidad = "Estados Unidos Mexicanos"), list(clave = "01", entidad = "Aguascalientes"),
  list(clave = "06", entidad = "Colima"), list(clave = "09", entidad = "Ciudad de M\u00e9xico"),
  list(clave = "17", entidad = "Morelos")
)
respuestas <- list(
  # El INEGI lista primero la mas reciente
  versiones = list(
    list(id = 2, version = "4.0", capa = "cem4_hs:hs"), list(id = 1, version = "3.0", capa = "cem30:hs")
  ),
  resoluciones_1 = lapply(1:5, function(i) {
    metros <- c(15, 30, 60, 90, 120)[i]
    resolucion(i, metros, paste0("cem30_workespace:cem3_r", metros))
  }),
  resoluciones_2 = list(resolucion(1, 15, "cem4_workespace:cem15m_3857")),
  nacional_1 = entidades, nacional_2 = entidades,
  archivo_1_15_00 = list(
    # Completo y en partes, sin orden
    archivo("3.0 Nacional a 15m parte 2", "CEM_V3_20170619_R15_NACIONAL_TIF.zip.002", "540.00 MB", "TIFF"),
    archivo("3.0 Nacional a 15m Completo", "CEM_V3_20170619_R15_NACIONAL_TIF.zip", "5.71 GB", "TIFF"),
    archivo("3.0 Nacional a 15m parte 1", "CEM_V3_20170619_R15_NACIONAL_TIF.zip.001", "540.00 MB", "TIFF")
  ),
  archivo_1_15_09 = list(archivo("Ciudad de M\u00e9xico a 15m", "CEM_V3_20170619_R15_E09_TIF.zip", "6.36 MB", "TIFF")),
  archivo_1_15_17 = list(archivo("Morelos a 15m", "CEM_V3_20170619_R15_E17_TIF.zip", "20.75 MB", "TIFF")),
  archivo_1_60_00 = list(
    archivo("3.0 Nacional a 60m Parte 1", "CEM_V3_20170619_R60_Nacional.zip.001", "512.00 MB", "BIL"),
    archivo("3.0 Nacional a 60m Parte 2", "CEM_V3_20170619_R60_Nacional.zip.002", "227.91 MB", "BIL")
  ),
  archivo_1_120_00 = list(archivo("3.0 Nacional a 120m", "CEM_V3_20170619_R120_Nacional.zip", "211.85 MB", "BIL")),
  archivo_1_120_06 = list(archivo("Colima a 120m", "CEM_V3_20170619_R120_E06.zip", "0.61 MB", "BIL")),
  archivo_1_120_09 = list(archivo("Ciudad de M\u00e9xico a 120m", "CEM_V3_20170619_R120_E09.zip", "0.15 MB", "BIL")),
  archivo_1_120_17 = list(archivo("Morelos a 120m", "CEM_V3_20170619_R120_E17.zip", "0.49 MB", "BIL")),
  archivo_2_15_00 = list(
    archivo("4.0 Nacional a 15m Completo", "e00_cem_r15_v4_tif.zip", "6.47 GB", "TIFF"),
    archivo("4.0 Nacional a 15m parte 1", "e00_cem_r15_v4_tif.zip.001", "0.97 GB", "TIFF")
  ),
  archivo_2_15_01 = list(archivo("4.0 Aguascalientes a 15m", "e01_cem_r15_v4_tif.zip", "23.70 MB", "TIFF")),
  archivo_2_15_09 = list(archivo("4.0 Ciudad de M\u00e9xico a 15m", "e09_cem_r15_v4_tif.zip", "8.32 MB", "TIFF")),
  archivo_2_15_17 = list(archivo("4.0 Morelos a 15m", "e17_cem_r15_v4_tif.zip", "25.80 MB", "TIFF"))
)
writeLines(
  jsonlite::toJSON(respuestas, auto_unbox = TRUE, pretty = TRUE), file.path(destino, "api.json"), useBytes = TRUE
)

message("Muestras en ", destino, ":")
muestras <- list.files(destino)
message(paste0("  ", muestras, "  ", file.size(file.path(destino, muestras)), collapse = "\n"))
