# Genera los archivos de muestra con los que se prueba sig_suelos() sin conexion
# (tests/testthat/fixtures/suelos).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_suelos.R
#
# Requiere el paquete sf y el programa zip.
#
# Los datos son inventados: unos cuantos poligonos y puntos por capa. Lo que imitan es la
# forma de los productos de Suelos, que se reviso el 28 de diciembre de 2026 en los archivos
# del INEGI (claude/investigacion-sue.md): carpetas y nombres de los archivos, nombres y tipos
# de las columnas principales, paginas de codigos, marcas y rarezas. Los .prj son, letra por
# letra, los del INEGI.
#
# Productos (producto_<archivo del INEGI>):
#
#   702825266691_s  Perfiles de la serie I. No trae .prj: sus coordenadas estan en NAD27. Un
#                   numero que falta viene como asteriscos, un punto no tiene geometria y un
#                   nombre trae una letra equivocada (ACUÐA). Pagina de codigos 0x57.
#   794551131916_s  Suelos de la serie II. Tampoco trae .prj. El nombre del archivo tiene un
#                   espacio. Latin-1, pagina 0x57. Incluye el mar (H2O) y otros paises (PE).
#   702825266707_s  Perfiles de la serie II, con fotografias. El DBF no declara su pagina de
#                   codigos y tiene letras con acento en los nombres de las columnas, y una
#                   columna que se llama NA (el sodio). Ceros sin medicion y codigos 999.
#   702825004223_s  Erosion: poligonos y sitios, en Latin-1 (pagina 0x59). Los poligonos de
#                   erosion en surcos no traen el tipo, la forma ni el grado, y algunos sitios
#                   traen en 0 la textura.
#   794551118313_s  Suelos y perfiles de la serie III, en UTF-8, con .CPG en mayusculas.
#                   Nombres de columna mezclados (Id_Sitio, pH, Na).
#
# Otros:
#
#   api_productos.json  Respuesta del servicio de productos del INEGI al programa de Suelos:
#                       los siete productos de todo el pais, cuatro de las 1,184 cartas y el
#                       mapa a escala 1:4 000 000. El servidor de las pruebas la entrega por
#                       paginas, como el del INEGI.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Este script requiere el paquete sf.")
}
destino <- file.path("tests", "testthat", "fixtures", "suelos")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
destino <- normalizePath(destino)

# Proyecciones ------------------------------------------------------------------------

# La misma Conica Conforme de Lambert, escrita de cuatro maneras
proyectada <- function(nombre, geograficas, datum) {
  paste0(
    'PROJCS["', nombre, '",GEOGCS["', geograficas, '",DATUM["', datum,
    '",SPHEROID["GRS_1980",6378137.0,298.257222101]],PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]],',
    'PROJECTION["Lambert_Conformal_Conic"],PARAMETER["False_Easting",2500000.0],PARAMETER["False_Northing",0.0],',
    'PARAMETER["Central_Meridian",-102.0],PARAMETER["Standard_Parallel_1",17.5],PARAMETER["Standard_Parallel_2",29.5],',
    'PARAMETER["Latitude_Of_Origin",12.0],UNIT["Meter",1.0]]'
  )
}
prj <- list(
  perfiles_ii = proyectada("Mexico_ITRF92_LCC", "GCS_Mexican_Datum_of_1993", "D_Mexican_Datum_of_1993"),
  erosion = proyectada("North_America_Lambert_Conformal_Conic", "GCS_ITRF_1992", "D_ITRF_1992"),
  serie_iii = proyectada("ITRF_1992_Lambert_Conformal_Conic", "GCS_ITRF_1992", "D_ITRF_1992")
)

# Geometrias inventadas, en metros -----------------------------------------------------

cuadros <- function(n, lado = 20000) {
  sf::st_sfc(lapply(seq_len(n), function(i) {
    x <- 2400000 + (i - 1) * lado
    y <- 1100000
    sf::st_polygon(list(rbind(c(x, y), c(x, y + lado), c(x + lado, y + lado), c(x + lado, y), c(x, y))))
  }))
}
# `cuales` repite el punto de un perfil en cada uno de sus horizontes
puntos <- function(cuales) {
  sf::st_sfc(lapply(cuales, function(i) if (is.na(i)) sf::st_point() else sf::st_point(c(2400000 + i * 5000, 1110000))))
}
capa <- function(atributos, geometrias) {
  sf::st_sf(atributos, geometry = geometrias, stringsAsFactors = FALSE)
}

# Escritura ------------------------------------------------------------------------------

escribir_bytes <- function(archivo, posicion, bytes) {
  conexion <- file(archivo, open = "r+b")
  on.exit(close(conexion))
  seek(conexion, where = posicion, rw = "write")
  writeBin(bytes, conexion)
  invisible(archivo)
}

# Escribe un shapefile. `pagina` es el byte de pagina de codigos del encabezado del DBF (0 =
# no declara ninguna). `nombres` cambia los nombres de las columnas en el archivo, en Latin-1.
escribir_capa <- function(carpeta, nombre, datos, proyeccion = NULL, codificacion = "ISO-8859-1", cpg = NULL, pagina = 0,
                          nombres = character()) {
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  base <- file.path(carpeta, nombre)
  # sf avisa que la capa no tiene proyeccion: el .prj se escribe despues
  suppressMessages(
    sf::st_write(datos, paste0(base, ".shp"), quiet = TRUE, layer_options = paste0("ENCODING=", codificacion))
  )
  unlink(paste0(base, c(".prj", ".cpg")))
  if (!is.null(proyeccion)) {
    cat(proyeccion, file = paste0(base, ".prj"))
  }
  if (!is.null(cpg)) {
    cat(cpg, file = paste0(base, ".CPG"))
  }
  dbf <- paste0(base, ".dbf")
  escribir_bytes(dbf, 29, as.raw(pagina))
  for (columna in names(nombres)) {
    bytes <- iconv(nombres[[columna]], from = "UTF-8", to = "latin1", toRaw = TRUE)[[1]]
    escribir_bytes(dbf, 32 * match(columna, names(datos)), c(bytes, raw(11 - length(bytes))))
  }
  invisible(base)
}

# Declara como numero la columna numero `campo` de un DBF: sf no escribe los asteriscos con
# que algunos programas llenan un numero que falta.
declarar_numerico <- function(dbf, campo, decimales) {
  escribir_bytes(dbf, 32 * campo + 11, charToRaw("N"))
  escribir_bytes(dbf, 32 * campo + 17, as.raw(decimales))
}

producto <- function(clave, escribir) {
  carpeta <- tempfile("muestra_suelos_")
  dir.create(carpeta)
  on.exit(unlink(carpeta, recursive = TRUE))
  escribir(carpeta)
  zip <- file.path(destino, paste0("producto_", clave, "_s.zip"))
  unlink(zip)
  anterior <- setwd(carpeta)
  utils::zip(zip, sort(list.files(".", recursive = TRUE)), flags = "-9Xq")
  setwd(anterior)
}
# Archivos del producto que no se descargan
relleno <- function(carpeta, archivo, bytes = 16) {
  ruta <- file.path(carpeta, archivo)
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  writeBin(as.raw((seq_len(bytes) * 97 + (seq_len(bytes) %/% 7) * 31) %% 256), ruta)
}

# Perfiles -----------------------------------------------------------------------------------

# Serie I. Los mismos lugares que los tres primeros perfiles de la serie II, en NAD27
lambert_27 <- "+proj=lcc +lat_0=12 +lon_0=-102 +lat_1=17.5 +lat_2=29.5 +x_0=2500000 +y_0=0 +datum=NAD27 +units=m +no_defs"
en_nad27 <- function(geometrias) {
  geometrias <- sf::st_transform(sf::st_set_crs(geometrias, 6362), lambert_27)
  sf::st_set_crs(geometrias, NA)
}
producto("702825266691", function(carpeta) {
  base <- escribir_capa(
    file.path(carpeta, "shape"), "perfilv12",
    capa(
      data.frame(
        IDENTIFI = c(1L, 1L, 2L, 3L, 4L), NOMBR_250 = c("HUIXTLA", "HUIXTLA", "CIUDAD ACU\u00d0A", "M\u00c9RIDA", "M\u00c9RIDA"),
        LIM_ROCA = c(NA, NA, "x", NA, NA), FAO68 = c("Hh", "Hh", "Bc", "E", "E"), NHORIZON = c(1L, 2L, 1L, 1L, 1L),
        PH = c("6.9", "7.1", "****", "7.8", "7.9"), MO = c(0.7, 0.4, 1.2, 2.5, 2.2), stringsAsFactors = FALSE
      ),
      en_nad27(puntos(c(1, 1, 2, 3, NA)))
    ),
    pagina = 0x57
  )
  declarar_numerico(paste0(base, ".dbf"), 6, 1)
  relleno(carpeta, "metadatos/con_nac_edaf_alfa_250k.html")
  relleno(carpeta, "doc/perfilv12.pdf")
})

# Serie II. El segundo horizonte del perfil 1 es roca: sin mediciones y con 999
producto("702825266707", function(carpeta) {
  escribir_capa(
    file.path(carpeta, "perfiles_suelos_shp"), "perfiles_serieii",
    capa(
      data.frame(
        ID_PERFIL = c("080112-1", "080112-2", "080113-1", "080114-1", "080114-2", "080115-1"),
        GPO_SUELO = c("LEPTOSOL", "LEPTOSOL", "FLUVISOL", "REGOSOL", "REGOSOL", "SOLONCHAK"),
        CALIF_PRIM = c("Endol\u00e9ptico", "Endol\u00e9ptico", "Calc\u00e1rico", "\u00c9utrico", "\u00c9utrico", "N"),
        GEOLOGIA = c("\u00cdgnea extrusiva", "\u00cdgnea extrusiva", "Suelo aluvial", "Caliza", "Caliza", "Lacustre"),
        LIM_SUP = c(0L, 20L, 0L, 0L, 30L, 0L), LIM_INF = c(20L, 999L, 40L, 30L, 999L, 50L),
        RAICES = c(1L, 0L, 2L, 1L, 0L, 0L), R = c(14L, 0L, 16L, 20L, 999L, 41L), L = c(28L, 0L, 30L, 25L, 999L, 30L),
        A = c(58L, 0L, 54L, 55L, 999L, 29L), PH = c(5.3, 0, 6.3, 7.9, 7.6, 8.8), SODIO = c(0.4, 0, 0.5, 1.1, 1.2, 20.4),
        ID_FOTO = c("N/D", "N/A", "080113-1", "N/D", "N/D", "N/D"), stringsAsFactors = FALSE
      ),
      puntos(c(1, 1, 2, 3, 3, 4))
    ),
    prj$perfiles_ii, nombres = c(GEOLOGIA = "GEOLOG\u00cdA", RAICES = "RA\u00cdCES", SODIO = "NA")
  )
  relleno(carpeta, "perfiles_suelos_shp/perfiles_serieii.sbn")
  relleno(carpeta, "fotos de perfiles de suelos/D1403/080113-1.jpg", 6000)
  relleno(carpeta, "metadatos/perfiles.txt")
})

# Serie III --------------------------------------------------------------------------------

producto("794551118313", function(carpeta) {
  datos <- file.path(carpeta, "conjunto_de_datos")
  escribir_capa(
    datos, "conj_nac_inf_edaf_esc_250k_ser_III_area",
    capa(
      data.frame(
        OBJECTID = 1:4, Clave_wrb = c("LPli-sk+PHlen-lo+RGlep/2G", "TCek-ub", "SA", "VRmz/3"), Grupo1 = c("LP", "TC", "SA", "VR"),
        Califp_g1 = c("li", "ek", "N/A", "mz"), Grupo2 = c("PH", "N", "N/A", "N"), Clase_tex = c("2", "N/A", "N/A", "3"),
        Lmte_sup = c("G", "N/A", "N/A", "N"), Shape_Area = c(1279461.65, 4277814.64, 852310.2, 96110.75),
        stringsAsFactors = FALSE
      ),
      cuadros(4)
    ),
    prj$serie_iii, "UTF-8", cpg = "UTF-8"
  )
  escribir_capa(
    datos, "conj_nac_inf_edaf_esc_250k_ser_III_pto",
    capa(
      data.frame(
        OBJECTID = 1:5, Id_Sitio = c("F1202-306", "F1202-306", "F1206-301", "F1206-302", "F1206-302"),
        Limite_sup = c(0L, 45L, 0L, 0L, 30L), Limite_inf = c(45L, 45L, 30L, 30L, 60L),
        HCl = c("Muy d\u00e9bil", "No disponible", "Ninguno", "Muy fuerte", "Fuerte"),
        Tam_gr_la = c("No aplicable", "No aplicable", "Fino", "NO APLICA", "Muy fino"),
        Cementac = c("N", "N/D", "N/A", "N", "N"), R = c(12L, 0L, 10L, 30L, 31L), L = c(12L, 0L, 11L, 30L, 30L),
        A = c(76L, 0L, 79L, 40L, 39L), pH = c(8.8, 0, 7, 7.9, 8.1), CO = c(0.2, 0, 0.3, 1.1, 0.4), Na = c(0.4, 0, 0.6, 0.2, 0.3),
        P2O5 = c(0, 0, 3.82, 0, 0), Fecha = as.Date(c("2013-09-09", "2013-09-09", "2013-09-10", "2002-10-28", "2002-10-28")),
        Tipo_eros = c("H\u00eddrica", "H\u00eddrica", "E\u00f3lica", "Ninguno", "Ninguno"), stringsAsFactors = FALSE
      ),
      puntos(c(6, 6, 7, 1, 1))
    ),
    prj$serie_iii, "UTF-8", cpg = "UTF-8"
  )
  relleno(carpeta, "conjunto_de_datos/conj_nac_inf_edaf_esc_250k_ser_III_area.sbn")
  relleno(carpeta, "conjunto_de_datos/conj_nac_inf_edaf_esc_250k_ser_III_pto.shp.xml")
  relleno(carpeta, "diccionario_de_datos/702825092023.pdf", 2000)
})

# Suelos de la serie II -------------------------------------------------------------------

producto("794551131916", function(carpeta) {
  datos <- file.path(carpeta, "794551131916", "conjunto_de_datos")
  escribir_capa(
    datos, "cdv_edaf_esc_250k_serie II_cont_nac",
    capa(
      data.frame(
        CLAVE_WRB = c("LPca/2", "ARcasoh/1", "H2O", "PE"), GRUPO1 = c("LP", "AR", "H2O", "PE"),
        CALIFS_G1 = c("ca", "ca", "N/A", "N/A"), CLASE_TEX = c(2L, 1L, 9L, 9L), N_G1 = c("LEPTOSOL", "ARENOSOL", "AGUA", "PAIS EXTRANJERO"),
        N_CS_G1 = c("Calc\u00e1rico", "Calc\u00e1rico", "N/A", "N/A"), N_G2 = c("PHAEOZEM", "N", "N/A", "N/A"),
        F_SUPERF = c("PEDREGOSA", "N", "N/A", "N/A"), CAL_POS = c("Definida", "Aproximada", "Definida", "Definida"),
        stringsAsFactors = FALSE
      ),
      cuadros(4)
    ),
    pagina = 0x57
  )
  relleno(carpeta, "794551131916/conjunto_de_datos/cdv_edaf_esc_250k_serie II_cont_nac.shp.xml")
  relleno(carpeta, "794551131916/diccionario_de_datos/702825224578_1.pdf", 2000)
})

# Erosion ------------------------------------------------------------------------------------

producto("702825004223", function(carpeta) {
  claves <- c("HL1", "HS2+HL1", "HL4", "HC3", "EM", "A", "HL3+HC2", "SE", "H2O", "AH")
  escribir_capa(
    file.path(carpeta, "SHAPE"), "Poligonos_erosion",
    capa(
      data.frame(
        OBJECTID = seq_along(claves), c_uni_ero = claves,
        T_ero_d = c("HIDRICA", NA, NA, "HIDRICA", "EOLICA", "ANTROPICA", "HIDRICA", NA, NA, "N/A"),
        F_ero_d = c("LAMINAR", NA, NA, "CARCAVAS", "MONTICULOS", "N/A", "LAMINAR", NA, NA, "N/A"),
        G_ero_d = c("LEVE", NA, NA, "FUERTE", "N/A", "N/A", "FUERTE", NA, NA, "N/A"),
        T_ero_s = c("N", NA, NA, "N", "N", "N/A", "HIDRICA", NA, NA, "N/A"), Tip_inf = "UNIDAD DE EROSI\u00d3N",
        stringsAsFactors = FALSE
      ),
      cuadros(length(claves))
    ),
    prj$erosion, pagina = 0x59
  )
  escribir_capa(
    file.path(carpeta, "SHAPE"), "Puntos_erosion",
    capa(
      data.frame(
        OBJECTID = 1:4, NUM_DEF = c("F1607_021", "F1607_006", "F1607_007", "F1607_008"), CLA_ERO_D = c("A", "SE", "HL1", "HC2"),
        EROSION = c("Antr\u00f3pica", "Sin Erosi\u00f3n Evidente", "H\u00eddrica Laminar Leve", "H\u00eddrica en C\u00e1rcavas Moderada"),
        F_ERO_D = c("N/A", "N/A", "L", "C"), G_ERO_D = c(0L, 0L, 1L, 2L),
        FECHA = as.Date(c("2008-06-25", "2009-06-22", "2008-03-27", "2012-10-04")), R = c(0L, 0L, 30L, 0L), L = c(0L, 0L, 31L, 5L),
        A = c(0L, 0L, 39L, 95L), CO = c(0, 0, 17.1, 1.3), DA = c(0, 0, 1.12, 1.4), stringsAsFactors = FALSE
      ),
      puntos(1:4)
    ),
    prj$erosion, pagina = 0x59
  )
  relleno(carpeta, "SHAPE/Poligonos_erosion.sbn")
  relleno(carpeta, "METADATOS/meta.txt")
  relleno(carpeta, "GUIA DE INTERPRETACION EROSION.pdf", 2000)
})

# Servicio de productos ------------------------------------------------------------------------

base <- "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/"
pais <- "Estados Unidos Mexicanos"
ficha <- function(clave, titulo, edicion, ruta, peso, escala = "1:250 000", extension = "SHP", serie = "", cobertura = "",
                  entidad = pais, siglas = "MB") {
  list(
    key = clave, titulo = titulo, entidad = entidad, edicion = edicion, escala = escala, serie = serie,
    cobertura_temp = cobertura,
    formatos = lapply(extension, function(formato) {
      sufijo <- switch(formato, SHP = "_s.zip", TIF = "_t.zip", GIF = "_g.zip", PDF = ".pdf")
      list(extension = formato, siglas = siglas, peso = peso, url = list(valor = paste0(base, ruta, clave, sufijo)))
    })
  )
}
edafologia <- "tematicas/Edafologia_hist/1_250_000/"
servicio <- list(
  success = TRUE,
  list = list(
    columnas = list(),
    mapas = list(
      ficha(
        "794551147160", "Conjunto Nacional de Formas del Terreno Aplicada a Suelos", 2025L, "tematicas/uso_suelo/", 353.87,
        extension = "TIF", cobertura = "2023"
      ),
      # El titulo de esta carta y sus rutas son los del servicio; hay 121 como ella
      ficha(
        "794551156308", "Carta edafol\u00f3gica Escala 1:250 000 Serie III H1102", 2025L, edafologia, 14.02, extension = c("GIF", "TIF"),
        serie = "III", cobertura = "2021", entidad = "Baja California"
      ),
      ficha(
        "794551131916", "Conjunto de datos vectorial edafol\u00f3gico. Escala 1:250 000 Serie II Continuo nacional", 2024L,
        paste0(edafologia, "serie II/"), 175.32, serie = "II", cobertura = "2002-2006"
      ),
      ficha(
        "794551118313", "Conjunto nacional de informaci\u00f3n edafol\u00f3gica. Escala 1:250 000 Serie III", 2024L,
        paste0(edafologia, "serie III/"), 166.27, serie = "III", cobertura = "10/03/2021"
      ),
      ficha(
        "702825004223", "Conjunto de Datos de Erosi\u00f3n del Suelo, Escala 1: 250 000 Serie I Continuo Nacional", 2014L, "erosion/",
        194.82, serie = "I"
      ),
      ficha(
        "702825266707", "Conjunto de datos de Perfiles de suelos. Escala 1:250 000. Serie II (Continuo Nacional)", 2013L,
        "perfil/cont_nacio/1_250_000/", 1.25, serie = "II", siglas = "GB"
      ),
      ficha(
        "702825235604", "Conjunto de Datos Vectorial Edafol\u00f3gico. Escala 1:250 000 Serie II Continuo Nacional Aguascalientes", 2007L,
        edafologia, 1.6, extension = c("PDF", "GIF", "TIF", "SHP"), serie = "II", entidad = "Aguascalientes, Jalisco, Nayarit, Zacatecas"
      ),
      ficha(
        "702825267636", "Conjunto de datos edafol\u00f3gicos. Escala 1:1 000 000 serie I", 2005L, "tematicas/PERFIL_SUELOS/", 16.67,
        "1:1 000 000", serie = "I"
      ),
      ficha(
        "702825266691", "Conjunto de datos Edafol\u00f3gicos alfanum\u00e9ricos. Escala 1:250 000. Serie I (Continuo Nacional)", 2004L,
        "perfil/1_250_000/", 1.68, serie = "I"
      ),
      ficha(
        "702825691684", "Mapa de Suelos Dominantes Estados Unidos Mexicanos", 1999L, "tematicas/Edafologia_hist/", 5.71, "1:4 000 000", "PDF"
      ),
      ficha(
        "702825234577", "Conjunto de datos vectoriales de la carta Edafol\u00f3gica escala 1:250 000 serie I Aguascalientes", 1998L,
        paste0(edafologia, "serie I/"), 1.64, serie = "I", entidad = "Aguascalientes, Jalisco, Nayarit, Zacatecas"
      ),
      ficha(
        "702825658014", "Carta edafol\u00f3gica. Tepeji del R\u00edo de Ocampo ", 1993L, "tematicas/Edafologia_hist/1_50_000/", 11.88, "1:50 000",
        "PDF", entidad = "Hidalgo"
      )
    )
  )
)
writeLines(
  jsonlite::toJSON(servicio, auto_unbox = TRUE, pretty = TRUE), file.path(destino, "api_productos.json"), useBytes = TRUE
)

message("Muestras de Suelos en ", destino, ":")
for (archivo in sort(list.files(destino))) {
  message("  ", archivo, " (", file.size(file.path(destino, archivo)), " bytes)")
}
