# Genera los archivos de muestra con los que se prueba sig_geol() sin conexion
# (tests/testthat/fixtures/geol).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_geol.R
#
# Requiere el paquete sf y el programa zip.
#
# Los datos son inventados: unos cuantos poligonos, lineas y puntos por capa. Lo que imitan es
# la forma de los productos de Geologia y Fisiografia, que se reviso el 28 de diciembre de 2026
# en los archivos del INEGI (claude/investigacion-geol.md): carpetas y nombres de los archivos,
# nombres y tipos de las columnas, paginas de codigos, marcas y rarezas. Las capas de todo el
# pais declaran la misma proyeccion que las del INEGI.
#
# Productos de todo el pais (producto_<archivo del INEGI>):
#
#   702825267575_s, 702825267599_s y 702825267582_s
#                   Provincias, subprovincias y topoformas. La capa esta en un zip guardado
#                   dentro del producto; el de las subprovincias lleva una letra que no esta en
#                   UTF-8. Latin-1 (pagina 0x59). Con el mar y un pais vecino.
#   702825267605_s  Fallas, en Latin-1.
#   702825267612_s  Minas. El nombre del archivo tiene espacios. Dos filas repiten a otra, y una
#                   mas esta en el mismo punto con otro mineral.
#   702825267827_s  Rocas de todo el pais, en Latin-1. La capa esta en un zip guardado dentro del
#                   producto, que el INEGI lista con la serie topografica. Con el mar y un pais vecino.
#   794551118276_s  Inventario de 2024: siete capas en UTF-8. La de movimientos en masa no
#                   declara su codificacion. Tres sismos traen la magnitud en "N/D" y, dos de
#                   ellos, en la tercera coordenada del punto. Uno trae un signo en lugar de la enie.
#   702825004662_s  Inventario de 2011: las dos capas que se ofrecen y una de las otras.
#   794551118269_s  Erosion costera: las cuatro capas que se ofrecen y la otra.
#   889463842736_s y 889463842743_s
#                   Petrografia de rocas igneas y metamorficas, con sus acentos.
#   889463842750_s y 889463842675_s
#                   Petrografia de rocas sedimentarias y fosiles: sin ningun acento, con un signo
#                   cualquiera en su lugar o la celda cortada ahi.
#
# Cartas a escala 1:250 000. Los vertices estan calculados en NAD27, como los del INEGI: las que
# son vecinas comparten los de su limite.
#
#   702825674595_s  E14-2. Tres capas en un zip guardado dentro del producto, sin .prj. Una roca
#                   tiene un hueco.
#   702825674625_s  E14-5, al sur de la E14-2.
#   702825674564_s  E14-1, al oeste de la E14-2.
#   702825236571_s  E13-3, al oeste de la E14-1, en otra zona UTM.
#   702825674649_s  E14-7. Declara ITRF92, que no es la suya. En una carpeta mas, dentro del zip.
#   702825236700_s  F13-7. Solo trae las rocas.
#   702825675011_s  F16-10. Sin otro zip adentro.
#
# Otros:
#
#   api_productos.json  Respuesta del servicio de productos del INEGI al programa de Geologia y
#                       Fisiografia: los 15 de todo el pais en shapefile, ocho de las 143 cartas y
#                       dos mapas en PDF. El servidor de las pruebas la entrega por paginas, como el
#                       del INEGI.
#   api_topografia.json La respuesta al programa de Topografia, solo con los de todo el pais: las
#                       rocas, otra capa de la misma serie, un conjunto nacional y una carta en PDF.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Este script requiere el paquete sf.")
}
destino <- file.path("tests", "testthat", "fixtures", "geol")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
destino <- normalizePath(destino)

# Proyecciones ------------------------------------------------------------------------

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
  itrf92 = proyectada("North_America_Lambert_Conformal_Conic", "ITRF92", "D_ITRF_1992"),
  inventario_2011 = proyectada("Lambert Conformal Conic", "ITRF_1992", "D_ITRF_1992"),
  itrf2008 = proyectada("MEXICO_ITRF_2008_LCC", "ITRF_2008", "D_ITRF_2008"),
  geograficas = paste0(
    'GEOGCS["GCS_Mexico_ITRF2008",DATUM["D_Mexico_ITRF2008",SPHEROID["GRS_1980",6378137.0,298.257222101]],',
    'PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]]'
  ),
  # La que declara la carta E14-7: la misma zona UTM, con otro datum
  utm_itrf92 = paste0(
    'PROJCS["ITRF_1992_UTM_Zone_14N",GEOGCS["GCS_ITRF_1992",DATUM["D_ITRF_1992",',
    'SPHEROID["GRS_1980",6378137.0,298.257222101]],PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]],',
    'PROJECTION["Transverse_Mercator"],PARAMETER["False_Easting",500000.0],PARAMETER["False_Northing",0.0],',
    'PARAMETER["Central_Meridian",-99.0],PARAMETER["Scale_Factor",0.9996],PARAMETER["Latitude_Of_Origin",0.0],',
    'UNIT["Meter",1.0]]'
  )
)

# Geometrias de las capas de todo el pais, en metros ---------------------------------------

cuadros <- function(n, lado = 20000, z = NULL) {
  sf::st_sfc(lapply(seq_len(n), function(i) {
    x <- 2400000 + (i - 1) * lado
    y <- 800000
    orilla <- rbind(c(x, y), c(x, y + lado), c(x + lado, y + lado), c(x + lado, y), c(x, y))
    sf::st_polygon(list(cbind(orilla, z)))
  }))
}
lineas <- function(n, z = NULL) {
  sf::st_sfc(lapply(seq_len(n), function(i) {
    x <- 2400000 + i * 5000
    sf::st_linestring(cbind(rbind(c(x, 800000), c(x + 1000, 804000), c(x, 809000)), z))
  }))
}
# `lugares` repite un punto; `z` es la tercera coordenada
puntos <- function(lugares, z = NULL) {
  sf::st_sfc(lapply(seq_along(lugares), function(i) {
    sf::st_point(c(2400000 + lugares[i] * 5000, 810000, if (!is.null(z)) rep_len(z, length(lugares))[i]))
  }))
}
capa <- function(atributos, geometrias) {
  sf::st_sf(atributos, geometry = geometrias, stringsAsFactors = FALSE)
}
datos <- function(...) {
  data.frame(..., stringsAsFactors = FALSE)
}

# Escritura --------------------------------------------------------------------------------

escribir_bytes <- function(archivo, posicion, bytes) {
  conexion <- file(archivo, open = "r+b")
  on.exit(close(conexion))
  seek(conexion, where = posicion, rw = "write")
  writeBin(bytes, conexion)
  invisible(archivo)
}

# Escribe un shapefile. `cpg` es lo que declara el archivo .cpg, y `pagina`, el byte de pagina de
# codigos del encabezado del DBF (0 = no declara ninguna).
escribir_capa <- function(carpeta, nombre, tabla, proyeccion = NULL, codificacion = "UTF-8", cpg = NULL, pagina = 0) {
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  base <- file.path(carpeta, nombre)
  # En la tercera dimension hay que decir el tipo de shapefile
  tipo <- c(POINT = "POINT", LINESTRING = "ARC", POLYGON = "POLYGON")[[as.character(sf::st_geometry_type(tabla)[1])]]
  opciones <- paste0(c("ENCODING=", "SHPT="), c(codificacion, paste0(tipo, if (!is.null(sf::st_z_range(tabla))) "Z")))
  # sf no escribe un numero de mas de ocho cifras con sus decimales: se guarda como texto y
  # despues se declara como numero en el encabezado del DBF
  grandes <- names(tabla)[vapply(tabla, function(x) is.numeric(x) && any(abs(x) >= 1e8), logical(1))]
  for (columna in grandes) {
    tabla[[columna]] <- sprintf("%.3f", tabla[[columna]])
  }
  # sf avisa que la capa no tiene proyeccion: el .prj se escribe despues
  suppressMessages(sf::st_write(tabla, paste0(base, ".shp"), quiet = TRUE, layer_options = opciones))
  unlink(paste0(base, c(".prj", ".cpg")))
  if (!is.null(proyeccion)) {
    cat(proyeccion, file = paste0(base, ".prj"))
  }
  if (!is.null(cpg)) {
    cat(cpg, file = paste0(base, ".cpg"))
  }
  dbf <- paste0(base, ".dbf")
  escribir_bytes(dbf, 29, as.raw(pagina))
  for (campo in match(grandes, names(tabla))) {
    escribir_bytes(dbf, 32 * campo + 11, charToRaw("N"))
    escribir_bytes(dbf, 32 * campo + 17, as.raw(3))
  }
  invisible(base)
}
# Las tres formas de declarar el texto: las ediciones de 2001 a 2011, las cartas y lo demas
latin1 <- function(carpeta, nombre, tabla, proyeccion) {
  escribir_capa(carpeta, nombre, tabla, proyeccion, "ISO-8859-1", pagina = 0x59)
}
utf8 <- function(carpeta, nombre, tabla, proyeccion) {
  escribir_capa(carpeta, nombre, tabla, proyeccion, cpg = "UTF-8")
}

temporal <- function() {
  carpeta <- tempfile("muestra_geol_")
  dir.create(carpeta)
  carpeta
}
# El programa zip guarda sin comprimir los archivos que ya son un zip, como el INEGI, salvo con
# la opcion -9
comprimir <- function(carpeta, zip) {
  unlink(zip)
  dir.create(dirname(zip), recursive = TRUE, showWarnings = FALSE)
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(zip, sort(list.files(".", recursive = TRUE)), flags = "-6Xq")
  invisible(zip)
}
producto <- function(clave, escribir) {
  carpeta <- temporal()
  on.exit(unlink(carpeta, recursive = TRUE))
  escribir(carpeta)
  comprimir(carpeta, file.path(destino, paste0("producto_", clave, "_s.zip")))
}
# Un zip guardado dentro del producto
interno <- function(zip, escribir) {
  carpeta <- temporal()
  on.exit(unlink(carpeta, recursive = TRUE))
  escribir(carpeta)
  comprimir(carpeta, zip)
}
# Archivos del producto que no se descargan. Su contenido no se comprime: son numeros que
# parecen al azar, siempre los mismos
relleno <- function(carpeta, archivo, bytes = 16) {
  ruta <- file.path(carpeta, archivo)
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  numeros <- Reduce(function(anterior, i) (anterior * 75 + 74) %% 65537, seq_len(bytes), 7919, accumulate = TRUE)
  writeBin(as.raw(numeros[-1] %% 256), ruta)
}

# Fisiografia --------------------------------------------------------------------------------

fisiografia <- function(clave, columna, entidades, claves, ...) {
  n <- length(entidades)
  tabla <- datos(
    OBJECTID = seq_len(n), AREA = 4e8 + seq_len(n) / 8, PERIMETER = 80000, NUMERO = seq_len(n) + 1, NUMERO_ID = seq_len(n),
    CLAVE = claves, FC = 6920L, ENTIDAD = entidades, ..., SHAPE_area = 4e8, SHAPE_len = 80000
  )
  names(tabla)[4:5] <- columna
  capa(tabla, cuadros(n))
}
producto("702825267575", function(carpeta) {
  interno(file.path(carpeta, "conjunto_de_datos", "provincias.zip"), function(dentro) {
    latin1(dentro, "provincias_fisiograficas", fisiografia(
      "702825267575", c("CNAL1FIP_", "CNAL1FIP_I"),
      c("PA\u00cdS EXTRANJERO", "PROVINCIA", "PROVINCIA", "CUERPO DE AGUA PERENNE"), c("P/E", "V", "X", "H2O"),
      NOMBRE = c("N/A", "SIERRA MADRE ORIENTAL", "EJE NEOVOLC\u00c1NICO", "N/A")
    ), prj$itrf92)
  })
  relleno(carpeta, "metadatos/provincias.txt", 2500)
})
producto("702825267599", function(carpeta) {
  interno(file.path(carpeta, "Subprovincias fisiogr#ficas.zip"), function(dentro) {
    latin1(dentro, "subprovincias_fisiograficas", fisiografia(
      "702825267599", c("CNAL1FIS_", "CNAL1FIS_I"),
      c("SUBPROVINCIA", "SUBPROVINCIA", "DISCONTINUIDAD FISIOGR\u00c1FICA"), c("57", "61", "100"),
      NOMBRE = c("LAGOS Y VOLCANES DE AN\u00c1HUAC", "SIERRAS Y VALLES GUERRERENSES", "VOLCANES DE COLIMA")
    ), prj$itrf92)
  })
  relleno(carpeta, "metadatos/subprovincias.txt")
})
# La letra que no esta en UTF-8 es la "a" con acento en la pagina de codigos de DOS
subprovincias <- file.path(destino, "producto_702825267599_s.zip")
bytes <- readBin(subprovincias, what = "raw", n = file.size(subprovincias))
patron <- charToRaw("fisiogr#ficas.zip")
for (lugar in which(bytes == as.raw(0x23))) {
  if (identical(bytes[lugar - 7 + seq_along(patron) - 1], patron)) {
    bytes[lugar] <- as.raw(0xa0)
  }
}
writeBin(bytes, subprovincias)
producto("702825267582", function(carpeta) {
  interno(file.path(carpeta, "conjunto_de_datos", "topoformas.zip"), function(dentro) {
    latin1(dentro, "sistema_de_topoformas", fisiografia(
      "702825267582", c("CNAL1FIT_", "CNAL1FIT_I"),
      c("SISTEMA DE TOPOFORMAS", "SISTEMA DE TOPOFORMAS", "PA\u00cdS EXTRANJERO"), c("100-0/03", "200-0/01", "P/E"),
      NOMBRE = c("Sierra", "Lomer\u00edo", "Pa\u00eds Extranjero"),
      DESCRIPCIO = c("SIERRA BAJA", "LOMER\u00cdO T\u00cdPICO", "N/A")
    ), prj$itrf92)
  })
  relleno(carpeta, "metadatos/topoformas.txt")
})

# Geologia a escala 1:1 000 000 ----------------------------------------------------------------

producto("702825267605", function(carpeta) {
  latin1(file.path(carpeta, "conjunto_de_datos"), "Fallasfracturas", capa(
    datos(
      OBJECTID = 1:4, FNODE_ = c(1L, 5L, 7L, 9L), TNODE_ = c(9L, 6L, 8L, 11L), LPOLY_ = 0L, RPOLY_ = 0L, LENGTH = 9222.6,
      CNAL_LG_ = 1:4, CNAL_LG_ID = 1:4, FC = c(12574L, 12573L, 3315L, 3320L),
      ENTIDAD = c("FRACTURA", "FRACTURA", "FALLA", "EJE ESTRUCTURAL"), TIPO = c("N/A", "N/A", "Normal", "Anticlinal"),
      DIRECCION = c("Noroeste-Sureste", "Noreste-Suroeste", "Norte-Sur", "Este-Oeste"),
      DES_BLOQUE = c("N/A", "N/A", "Al este", "N/A"), REPRESENTA = c("Definida", "Definida", "Aproximada", "Definida"),
      SHAPE_len = 9222.6
    ),
    lineas(4)
  ), prj$itrf92)
})
producto("702825267612", function(carpeta) {
  lugares <- c(1, 1, 1, 1, 2, 3, 4)
  latin1(file.path(carpeta, "conjunto_de_datos"), "Minas y otras ubicaciones geologicas", capa(
    datos(
      OBJECTID = 1:7, AREA = 0, PERIMETER = 0, CNAL_PTG_ = c(1, 2, 3, 4, 5, 6, 7), CNAL_PTG_I = c(1, 2, 3, 4, 5, 6, 7),
      FC = c(12389L, 12389L, 12389L, 12389L, 12389L, 12212L, 12400L), X_COORD = 2400000 + lugares * 5000, Y_COORD = 810000,
      ENTIDAD = c("MINA", "MINA", "MINA", "MINA", "MINA", "APARATO VOLC\u00c1NICO", "ZONA GEOT\u00c9RMICA"),
      TIPO = c("N/A", "N/A", "N/A", "N/A", "N/A", "Inactivo", "N/A"),
      # La segunda y la cuarta repiten a la primera
      P_MINERAL = c("Tungsteno", "Tungsteno", "Plata", "Tungsteno", "Tungsteno", "N/A", "N/A"),
      S_MINERAL = c("Cobre", "Cobre", "Cobre", "Cobre", "Cobre", "N/A", "N/A"),
      T_MINERAL = c("Ninguno", "Ninguno", "Ninguno", "Ninguno", "Ninguno", "N/A", "N/A")
    ),
    puntos(lugares)
  ), prj$itrf92)
})

producto("702825267827", function(carpeta) {
  interno(file.path(carpeta, "conjunto_de_datos", "cdv_serietopo_1_1_000_000_rocas.zip"), function(dentro) {
    no_aplica <- "N/A"
    latin1(dentro, "rocas", capa(
      datos(
        OBJECTID = 1:5, AREA = 4e8 + 1:5 / 8, PERIMETER = 80000, CNAL_PG_ = 2:6, CNAL_PG_ID = 1:5,
        CLAVE = c("P/E", "H2O", "Ki(cz)", "K(Igei)", "Q(s)"), FC = c(16920L, 6292L, 13289L, 13549L, 12600L),
        ENTIDAD = c(
          "PA\u00cdS EXTRANJERO", "CUERPO DE AGUA PERENNE", "UNIDAD CRONOESTRATIGR\u00c1FICA",
          "UNIDAD CRONOESTRATIGR\u00c1FICA", "SUELO"
        ),
        CLASE = c(no_aplica, no_aplica, "Sedimentaria", "\u00cdgnea extrusiva", no_aplica),
        TIPO = c(no_aplica, no_aplica, "Caliza", "\u00cdgnea extrusiva intermedia", no_aplica),
        ERA = c(no_aplica, no_aplica, "Mesozoico", "Mesozoico", "Cenozoico"), SUB_ERA = no_aplica,
        SISTEMA = c(no_aplica, no_aplica, "Cret\u00e1cico", "Cret\u00e1cico", "Cuaternario"), UNION_SIST = no_aplica,
        SERIE = c(no_aplica, no_aplica, "Cret\u00e1cico inferior", "N/D", no_aplica), UNION_SER = no_aplica,
        SHAPE_area = 4e8, SHAPE_len = 80000
      ),
      cuadros(5)
    ), prj$itrf92)
  })
  relleno(carpeta, "metadatos/geologia1m.html")
})

# Inventario de fenomenos geologicos -------------------------------------------------------------

producto("794551118276", function(carpeta) {
  de <- file.path(carpeta, "conjunto_de_datos")
  n_d <- "N/D"
  utf8(de, "sismo_infg_v3", capa(
    datos(
      MAGNITUD = c("5.5", n_d, n_d, n_d, "3.9"), INTENSIDAD = n_d, PROF = c("10", "58", "22", "5", "16"),
      TIEMPO = c("01:12:11", "04:49:17", "11:30:19", "10:01:00", "23:40:02"), LATITUD = 16.3, LONGITUD = -97.9,
      ENTIDAD = c("Baja California", "N", "Oaxaca", "Oaxaca", "N"), MUNICIPIO = c("002", "N", "414", "414", "N"),
      LOCALIDAD = c(
        "Guadalupe Victoria", "133 km al SUROESTE de PIJIJIAPAN, CHIS", "Pinotepa Nacional", "N",
        "71 km al NOROESTE de PUERTO PE?ASCO, SON"
      ),
      REGISTRO = c("09/02/2008", "08/09/2017", "09/04/2018", "03/03/1912", "10/10/2010"),
      F_INF = "Servicio Sismol\u00f3gico Nacional", OBSERVA = "Recopilaci\u00f3n cibergr\u00e1fica federal.",
      REPRESENTA = "Definida"
    ),
    puntos(1:5, z = c(0, 8.2, 4, 0, 0))
  ), prj$itrf2008)
  utf8(de, "aparato_volcanico_infg_v3", capa(
    datos(
      TIPO = c("Domo de lava", "Cono de escoria"), NOMBRE = c("Cerro Prieto", "Paricut\u00edn"), COND = c("Activo", "Extinto"),
      ALTITUD = c("223", "2774"), ENTIDAD = c("Baja California", "Michoac\u00e1n de Ocampo"), MUNICIPIO = c("002", "058"),
      OBSERVA = c("N", "Se ubica en el Campo volc\u00e1nico Michoac\u00e1n-Guanajuato.")
    ),
    puntos(1:2)
  ), prj$itrf2008)
  # Sin .cpg y sin pagina de codigos
  escribir_capa(de, "movimiento_masa_infg_v3", capa(
    datos(
      TIPO = c("Deslizamiento", "Flujo", "Ca\u00eddo", "Deslizamiento"), CLASE = "N", SUBCLASE = "N/A",
      DETONANTE = c(n_d, "Lluvias prolongadas", n_d, "Sismo"), PRE_ANUAL = c(1300L, 1200L, 900L, 2500L), VOLUMEN = n_d,
      LITOLOGIA = c("Aluvial", "Arenisca-Andesita", "Caliza", "Lutita"),
      ENTIDAD = c("Chiapas", "Oaxaca", "Hidalgo", "Chiapas"), MUNICIPIO = c("004", "024", "084", "101"),
      LOCALIDAD = c("N", "Agua Paloma", "Zimap\u00e1n", "Tapilula"), F_INF = c("Google Earth_2011", "Google Earth_2011", n_d, n_d)
    ),
    puntos(1:4, z = 0)
  ), prj$itrf2008)
  utf8(de, "inundacion_infg_v3", capa(
    datos(
      FACTOR = "Climatol\u00f3gico", MAGNITUD = c("Baja", "Intensa", "Intensa"), AFECTACION = "Poblaci\u00f3n",
      # Un evento de dos entidades
      ENTIDAD = c("Aguascalientes", "Tabasco, Chiapas", "Tabasco"), MUNICIPIO = c("010", "004", "004"),
      LOCALIDAD = c("El Llano", "Villahermosa", "Villahermosa"), REGISTRO = c("25/08/2008", "2007", "1999")
    ),
    puntos(1:3)
  ), prj$itrf2008)
  utf8(de, "sitio_informacion_infg_v3", capa(
    datos(
      CAUSA = c("Construcci\u00f3n de complejos tur\u00edsticos", n_d), DESGASTE = c("Aguda", "Apreciable"),
      ENTIDAD = c("Baja California", "Quintana Roo"), TOPONIMO = "N/A", REGISTRO = c("1972", "1985")
    ),
    puntos(1:2, z = 0)
  ), prj$itrf2008)
  subsidencia <- function(n) {
    datos(
      CAUSA = rep_len(c("Extracci\u00f3n de fluidos", "Descenso del nivel fre\u00e1tico"), n), INTENSIDAD = "M\u00ednimo",
      DIRECCION = "40", B_HUNDIDO = "SW", ENTIDAD = rep_len(c("Aguascalientes", "Guanajuato", "Aguascalientes"), n),
      MUNICIPIO = "001", ANO = n_d, MES = n_d
    )
  }
  utf8(de, "subsidencia_linea_infg_2023", capa(subsidencia(3), lineas(3, z = 0)), prj$itrf2008)
  utf8(de, "subsidencia_punto_infg_2023", capa(subsidencia(2), puntos(1:2, z = 0)), prj$itrf2008)
  relleno(carpeta, "diccionario_de_datos/inventario.pdf", 3000)
  relleno(carpeta, "conjunto_de_datos/sismo_infg_v3.sbn", 64)
})
producto("702825004662", function(carpeta) {
  de <- file.path(carpeta, "conjunto_de_datos")
  latin1(de, "infg_col", capa(
    datos(
      COL_ = 1:3, COL_ID = 1:3, O_ESPACIAL = "Colapso", CAUSA = "N/D", AFECTACION = c("Infraestructura urbana", "N", "N/D"),
      ENTIDAD = c("Chihuahua", "Tabasco", "M\u00e9xico"), MUNICIPIO = c("037", "004", "020"),
      LOCALIDAD = c("Ju\u00e1rez", "Villahermosa", "N"), REGISTRO = c("08/04/1983", "21/11/2008", "N/D")
    ),
    puntos(1:3)
  ), prj$inventario_2011)
  latin1(de, "Infg_indpg", capa(
    datos(
      AREA = 4e8, PERIMETER = 80000, IND_ = 1:2, IND_ID = 1:2, O_ESPACIAL = "Inundaci\u00f3n", FACTOR = "Climatol\u00f3gico",
      ENTIDAD = "Guanajuato", MUNICIPIO = c("037", "002"), LOCALIDAD = c("Silao", "La Presa"), REGISTRO = c("1998", "06/09/2003")
    ),
    cuadros(2)
  ), prj$inventario_2011)
  latin1(de, "Infg_sis", capa(datos(SIS_ = 1L, MAGNITUD = "4.1"), puntos(1)), prj$inventario_2011)
})

# Erosion costera -----------------------------------------------------------------------------------

producto("794551118269", function(carpeta) {
  de <- file.path(carpeta, "conjunto_de_datos")
  utf8(de, "conjnal_de_sf_erosion_playa", capa(
    datos(
      ENTIDAD = c("Sonora", "Quintana Roo", "Jalisco", "Jalisco", "Sonora", "Colima", "Yucat\u00e1n"),
      MUNICIPIO = c("Huatabampo", "Isla Mujeres", "La Huerta", "La Huerta", "Guaymas", "Tecom\u00e1n", "Progreso"),
      TASA = c("0", "3000", "0", "0", "1", "1", "250"),
      CONDICION = c("N/D", "Aguda", "Acreci\u00f3n", "Acreci\u00f3n", "Estable", "Estable", "Estable"),
      OBSERVACIO = c("N", "Per\u00edodo 1988-2015.", "N", "N", "N", "N", "N"), CALIF_P = "Definida"
    ),
    lineas(7)
  ), prj$itrf2008)
  utf8(de, "conjnal_de_sf_geomorfologia_costera", capa(
    datos(
      ENTIDAD = c("Baja California", "Jalisco"), TIPO_COSTA = c("Costa no diferenciada con playa", "Costa rocosa"),
      FECHA_IMAG = c("2021", "2016"), FUENTE_INF = c("Google Earth", "DigitalGlobe"), OBSERVACIO = "N"
    ),
    lineas(2, z = 0)
  ), prj$itrf2008)
  utf8(de, "conjnal_de_sf_infraestructura_costera", capa(
    datos(
      ENTIDAD = c("Chiapas", "Quintana Roo"), MUNICIPIO = c("Tapachula", "Solidaridad"), TIPO_INFRA = c("Escollera", "Rompeolas"),
      LOCALIDAD = c("Puerto Madero", "Capt\u00e1n Lafitte"), FECHA_IMAG = c("2016", "2011")
    ),
    cuadros(2, z = 0)
  ), prj$itrf2008)
  utf8(de, "conjnal_de_sf_transecto_playa", capa(
    datos(
      CLAVE = c("2-2", "36-4"), LATITUD = c("32\u00b0 22' 31.100\"", "15\u00b0 45' 33.688\""),
      LONGITUD = c("-117\u00b0 4' 35.692\"", "-96\u00b0 53' 24.278\""), FECHA = c("11/10/2021", "23/04/2017"),
      OBSERVACIO = c("Playa amplia con un talud de 60\u00b0.", "\u00c1rea suavizada.")
    ),
    puntos(1:2, z = 2)
  ), prj$itrf2008)
  utf8(de, "conjnal_de_sf_sitio_informacion_erosion_costera", capa(datos(NO_SITIO = 31L), puntos(1, z = 0)), prj$itrf2008)
})

# Petrografia -----------------------------------------------------------------------------------------

lugares_petrografia <- function(n) {
  sf::st_sfc(lapply(seq_len(n), function(i) sf::st_point(c(-100 - i / 8, 20 + i / 16))))
}
petrografia <- function(clave, archivo, tabla) {
  producto(clave, function(carpeta) {
    utf8(file.path(carpeta, "conjunto_de_datos"), archivo, capa(tabla, lugares_petrografia(nrow(tabla))), prj$geograficas)
    relleno(carpeta, "metadatos/petrografia.pdf", 1200)
  })
}
petrografia("889463842736", "rocas_igneas", datos(
  Reporte = c("19990049", "19741066"), "L\u00e1mina" = 2:1, nom_estado = c("Sonora", "Nuevo Le\u00f3n"),
  cve_carta = c("H128", "E132"),
  text_macro = "Faner\u00edtica", Minerales = c("Ferromagnesianos,  \u00d3xidos", "Feldespatos"),
  Origen = c("Volc\u00e1nica", "Intrusiva"), clasif = c("Basalto", "Granito"), Observa = "N/D",
  Fecha = c("01/01/1999", "07/01/2012"),
  check.names = FALSE
))
petrografia("889463842743", "rocas_metamorficas", datos(
  Reporte = c("19990123", "19740004"), Lamina = 1L, Nom_estado = c("Sonora", "Jalisco"), Cve_carta = c("H125", "F1311"),
  Tex_macro = c("N/D", "Esquistosa"), Text_micro = "Granobl\u00e1stica", Clase_quim = c("Cuarzo feldesp\u00e1tico", "N/D"),
  Clasif = c("Esquisto", "N/D"), Fecha = c("01/01/1999", "14/02/2000")
))
# Lo que se espera de cada celda esta en test-sig_geol.R
petrografia("889463842750", "rocas_sedimentarias", datos(
  Reporte = c("19840157", "19830018", "19830019", "19830020", "19840021", "19840022", "19840023"),
  Lamina = c(2L, 2L, 1L, 1L, 1L, 1L, 1L),
  Nom_estado = c("Nuevo Le", "Yucat1n", "M9xico", "Ciudad de M@xico", "San Luis Potos", "Quer0taro", "Sonora"),
  Cve_carta = c("G147", "F1610", "E142", "E142", "F144", "F148", "H125"),
  Color = c("Gris", "Caf5 claro", "Marr", "Blanco crema", "Gris m s oscuro", "Rojo", "Caf"),
  Text_macro = c("Pel1tica", "Cl/stica", "Pel", "N/D", "N/A", "Psam'tica", "Clastica"),
  Minerales = c("Arcillas,  5xidos", "Arcillas", "Silice", "4xidos", "Cuarzo,  s;lice", "N/D", "Calcita"),
  Aloquimic = c("Aloqu,micos", "Oolitos", "F8siles", "N/D", "Foramin7feros", "Fragmentos fosil", "N/D"),
  Desc_muest = c(
    "La roca est* fracturada en esta parte", "Mayor a 2 mm", "Roca de la formacijn M2ndez", "Roca de la regi",
    "Vetillas de calcita", "Seg,n el reporte.  5xidos en las fracturas", "N/D"
  ),
  Clasif = c("Lutita", "Caliza fosil4fera", "Caliza", "Arenisca", "Lutita", "Caliza fosil", "Caliza"),
  Observa = c(
    "Cavidades de disolucisn", "Cavidades por disoluci", "Se observ", "La estratificacizn es horizontal", "Roca (4gnea)",
    "Roca con estratificaci", "N/D"
  ),
  Fecha = "20/03/1984", Calif_pos = "Aproximada"
))
petrografia("889463842675", "fosiles", datos(
  Reporte = c("19810462", "19810463", "19790011"), Lamina = 0L, Nom_estado = c("Quer0taro", "Michoac7n de Ocampo", "Hidalgo"),
  Cve_carta = c("F148", "E141", "F1411"),
  Registro1 = c("Ciliata, Spirotrichida, Calcisphaerulidae", "Rhizopoda, Foraminiferida, Rotaliporidae", "Mollusca"),
  Registro2 = "N/A", Microfacie = c("Micrntica de radiolarios", "Biomicrita de radiolarios", "N/D"),
  Medio_sed = c("N/D", "Marino pel gico", "Marino ner"), pos_crono = c("Albiano", "Jur sico superior", "Cret1cico"),
  Fecha = as.Date(c("1981-11-04", "1981-11-04", "1979-05-20")), calif_pos = "Aproximada"
))

# Cartas ------------------------------------------------------------------------------------------------

# De longitud y latitud a la zona UTM, con el elipsoide de NAD27, al milimetro
utm <- function(vertices, zona) {
  round(sf::sf_project("+proj=longlat +ellps=clrk66", paste0("+proj=utm +zone=", zona, " +ellps=clrk66"), vertices), 3)
}
poligono <- function(zona, ...) {
  sf::st_polygon(lapply(list(...), function(anillo) {
    vertices <- utm(matrix(anillo, ncol = 2, byrow = TRUE), zona)
    rbind(vertices, vertices[1, ])
  }))
}
# Una carta mide dos grados de longitud por uno de latitud. Tiene un poligono de cada lado de su
# meridiano central, con un vertice a la mitad de cada orilla. `lago` hace un hueco en el segundo y pone
# ahi otro poligono.
poligonos_carta <- function(oeste, sur, zona, lago = FALSE) {
  norte <- sur + 1
  centro <- oeste + 1
  este <- oeste + 2
  medio <- sur + 0.5
  agua <- c(centro + 0.4, sur + 0.4, centro + 0.4, sur + 0.6, centro + 0.6, sur + 0.6, centro + 0.6, sur + 0.4)
  derecho <- c(centro, sur, centro, norte, este, norte, este, medio, este, sur)
  sf::st_sfc(c(
    list(poligono(zona, c(oeste, sur, oeste, medio, oeste, norte, centro, norte, centro, sur))),
    list(if (lago) poligono(zona, derecho, rev(agua)[c(2, 1, 4, 3, 6, 5, 8, 7)]) else poligono(zona, derecho)),
    if (lago) list(poligono(zona, agua))
  ))
}

# `unidades` son la clave, la clase, el tipo y el sistema de cada poligono. `estructuras` y `sitios` dicen
# si la carta trae esas capas; `dentro`, la carpeta de los archivos en el zip guardado dentro del producto,
# o NULL si no hay otro zip.
carta <- function(clave, archivo, oeste, sur, unidades, lago = FALSE, estructuras = TRUE, sitios = TRUE, dentro = "",
                  proyeccion = NULL) {
  zona <- as.integer(substr(archivo, 2, 3))
  numerar <- function(tabla, terminacion, lugar) {
    nombres <- paste0(toupper(archivo), terminacion, "_", c("", "ID"))
    names(tabla)[lugar] <- substr(nombres, 1, 10)
    tabla
  }
  escribir <- function(carpeta) {
    poligonos <- poligonos_carta(oeste, sur, zona, lago)
    n <- length(poligonos)
    agua <- c(rep(FALSE, 2), if (lago) TRUE)
    n_a <- "N/A"
    rocas <- datos(
      AREA = round(as.numeric(sf::st_area(poligonos)), 3), PERIMETER = 640000, a = seq_len(n) + 1L, b = seq_len(n),
      CLAVE = unidades$clave, FC = ifelse(agua, 6292L, 7333L),
      ENTIDAD = ifelse(agua, "CUERPO DE AGUA PERENNE", "UNIDAD CRONOESTRATIGR\u00c1FICA"), CLASE = unidades$clase,
      TIPO = unidades$tipo, ERA = ifelse(agua, n_a, "Mesozoico"), DIV_ERA = n_a, SISTEMA = unidades$sistema, UNION_SIST = n_a,
      SERIE = n_a, UNION_SER = n_a
    )
    guardar <- function(tabla, geometrias, terminacion) {
      escribir_capa(
        carpeta, paste0(archivo, tolower(terminacion)), capa(tabla, geometrias), proyeccion, "ISO-8859-1", pagina = 0x57
      )
    }
    guardar(numerar(rocas, "PG", 3:4), poligonos, "PG")
    if (estructuras) {
      trazo <- function(desde) {
        sf::st_linestring(utm(cbind(oeste + desde + c(0, 0.2, 0.5), sur + c(0.2, 0.3, 0.7)), zona))
      }
      lineas <- sf::st_sfc(trazo(0.2), trazo(1.2))
      guardar(numerar(datos(
        FNODE_ = c(4L, 2L), TNODE_ = c(5L, 7L), LPOLY_ = 0L, RPOLY_ = 0L, LENGTH = round(as.numeric(sf::st_length(lineas)), 3),
        a = 1:2, b = 1:2, FC = c(3316L, 3320L), ENTIDAD = c("FALLA", "FRACTURA"), TIPO = c("NORMAL", n_a), MOV_HOR = n_a,
        MOV_VER = c("IZQUIERDA", n_a), INCLINA_ = n_a, BUZAMIENTO = n_a, REPRESENTA = c("DEFINIDA", "INFERIDA")
      ), "LG", 6:7), lineas, "LG")
    }
    if (sitios) {
      lugares <- utm(cbind(oeste + c(0.3, 0.7, 1.7), sur + c(0.4, 0.8, 0.5)), zona)
      guardar(numerar(datos(
        AREA = 0, PERIMETER = 0, a = 1:3, b = 1:3, FC = c(561L, 330L, 14L), X_COORD = lugares[, 1], Y_COORD = lugares[, 2],
        ENTIDAD = c("PUNTO DE VERIFICACI\u00d3N", "ESTRATO", "MINA"), ANALISIS = c("N/D", n_a, n_a), NO_PTO = c("25", n_a, n_a),
        TIPO = c(n_a, "INCLINADO", n_a), RUMBO = c(n_a, "NW 45", n_a), P_MINERAL = c(n_a, n_a, "Plata")
      ), "PTG", 3:4), sf::st_sfc(lapply(1:3, function(i) sf::st_point(lugares[i, ]))), "PTG")
    }
  }
  producto(clave, function(carpeta) {
    if (is.null(dentro)) {
      escribir(file.path(carpeta, "conjunto_de_datos"))
    } else {
      interno(file.path(carpeta, "conjunto_de_datos", "cdgv_1_250_000_serie1.zip"), function(raiz) {
        escribir(if (nzchar(dentro)) file.path(raiz, dentro) else raiz)
      })
    }
    relleno(carpeta, "metadatos/dconj250ge.rtf", if (archivo == "e1402") 2500 else 16)
  })
}
unidad <- function(clave, clase, tipo, sistema) {
  datos(clave = clave, clase = clase, tipo = tipo, sistema = sistema)
}
dos <- unidad(
  c("Ki(cz)", "Q(al)"), c("Sedimentaria", "N/A"), c("Caliza", "Aluvial"), c("Cret\u00e1cico", "Cuaternario")
)
carta("702825674595", "e1402", -100, 19, unidad(
  c("Ts(Igeb)", "Q(al)", "H2O"), c("\u00cdgnea extrusiva", "N/A", "N/A"), c("Ignea extrusiva b\u00e1sica", "Aluvial", "N/A"),
  c("Terciario", "Cuaternario", "N/A")
), lago = TRUE)
carta("702825674625", "e1405", -100, 18, dos)
carta("702825674564", "e1401", -102, 19, dos)
carta("702825236571", "e1303", -104, 19, dos)
carta("702825674649", "e1407", -102, 17, dos, dentro = "cdgv_1_250_000_serie1", proyeccion = prj$utm_itrf92)
carta("702825236700", "f1307", -108, 21, dos, estructuras = FALSE, sitios = FALSE)
carta("702825675011", "f1610", -90, 20, dos, dentro = NULL)

# Servicio de productos ------------------------------------------------------------------------------------

base <- "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/"
pais <- "Estados Unidos Mexicanos"
ficha <- function(clave, titulo, edicion, ruta, peso, escala = "1:250 000", extension = "SHP", entidad = pais, serie = "",
                  siglas = "MB") {
  list(
    key = clave, titulo = titulo, entidad = entidad, edicion = edicion, escala = escala, serie = serie, cobertura_temp = "",
    formatos = list(list(
      extension = extension, siglas = siglas, peso = peso,
      url = list(valor = paste0(base, ruta, clave, if (extension == "SHP") "_s.zip" else "_pdf.zip"))
    ))
  )
}
fisio <- function(clave, titulo, peso) {
  ficha(
    clave, paste0("Conjunto de datos vectoriales Fisiogr\u00e1ficos. Continuo Nacional serie I. ", titulo), 2001L,
    "tematicas/FISIOGRAFIA/", peso, "1:1 000 000", serie = "I"
  )
}
petro <- function(clave, titulo, peso) {
  ficha(
    clave, paste("Conjunto de datos nacional de informaci\u00f3n petrogr\u00e1fica", titulo), 2019L, "tematicas/GEOLOGIA/", peso
  )
}
geologia <- function(clave, titulo, peso) {
  ficha(
    clave, paste0("Conjunto de datos vectoriales Geol\u00f3gicos. Continuo Nacional. ", titulo), 2002L,
    "tematicas/GEOLOGIA/", peso, "1:1 000 000"
  )
}
susceptibilidad <- function(clave, titulo, ruta, peso) {
  ficha(
    clave, paste("Conjunto de datos nacional de Susceptibilidad al Fen\u00f3meno de", titulo, "2012-2022"), 2024L, ruta, peso
  )
}
historica <- "tematicas/Geologia_hist/1_250_000/"
de_carta <- function(clave, nombre, edicion, peso, entidad, siglas = "KB") {
  ficha(
    clave, paste("Conjunto de datos vectoriales Geol\u00f3gicos serie I.", nombre), edicion, historica, peso, entidad = entidad,
    serie = "I", siglas = siglas
  )
}
aguascalientes <- "Aguascalientes, Jalisco, Nayarit, Zacatecas"
servicio <- list(
  success = TRUE,
  list = list(
    columnas = list(),
    mapas = list(
      susceptibilidad("794551118269", "Erosi\u00f3n Costera", "Fenomeno/Erosion/", 31.78),
      susceptibilidad("794551118252", "Movimiento en Masa", "Fenomeno/Movimiento/", 2.43),
      susceptibilidad("794551118283", "Subsidencia", "Fenomeno/Subsidencia/", 1.92),
      ficha(
        "794551118276", "Inventario nacional de fen\u00f3menos geol\u00f3gicos. Tercera edici\u00f3n", 2024L, historica, 10.96
      ),
      ficha(
        "889463842767", "Inventario nacional de fen\u00f3menos geol\u00f3gicos. Escala 1:250 000", 2020L, historica, 15.03
      ),
      ficha(
        "889463807490", "Mapa de Susceptibilidad del Fen\u00f3meno de Movimiento en Masa, Carso Huasteco Norte", 2020L,
        "Fenomeno/Movimiento/", 31.64, "1:350 000", "PDFZIP", "San Luis Potos\u00ed, Quer\u00e9taro, Guanajuato, Hidalgo"
      ),
      ficha(
        "889463807513", "Mapa de susceptibilidad del fen\u00f3meno de subsidencia en el Valle de Ameca, Jalisco", 2020L,
        "Fenomeno/Subsidencia/", 16.69, "1:25 000", "PDFZIP", "Jalisco"
      ),
      petro("889463842736", "rocas \u00edgneas", 2.11), petro("889463842750", "rocas sedimentarias", 2.19),
      petro("889463842743", "rocas metam\u00f3rficas", 1.68), petro("889463842675", "f\u00f3siles", 1.83),
      ficha("702825004662", "Inventario nacional de fen\u00f3menos geol\u00f3gicos. Escala 1:250 000", 2011L, historica, 2.66),
      # La carta de Aguascalientes esta dos veces
      de_carta("702825219413", "Aguascalientes", 2002L, 460.25, aguascalientes),
      geologia("702825267605", "Fallas fracturas ", 2.4),
      geologia("702825267612", "Minas otras ubicaciones geol\u00f3gicas ", 0.27),
      fisio("702825267575", "Provincias fisiogr\u00e1ficas", 4.57),
      fisio("702825267599", "Subprovincias fisiogr\u00e1ficas", 6.92),
      fisio("702825267582", "Sistema topoformas", 23.14),
      de_carta("702825674649", "Zihuatanejo", 1985L, 1007.12, "Guerrero"),
      # La lista de entidades de esta y de la siguiente es la del servicio: no es la del registro
      de_carta("702825236571", "Colima", 1984L, 794.31, "Colima, Jalisco, Michoac\u00e1n de Ocampo"),
      de_carta("702825236700", "Islas Mar\u00edas", 1984L, 58.42, "Territorio Insular"),
      de_carta("702825675011", "M\u00e9rida", 1984L, 648.47, "Yucat\u00e1n, Campeche, Quintana Roo"),
      de_carta("702825674564", "Morelia", 1983L, 936.53, "Michoac\u00e1n de Ocampo, Guanajuato, Jalisco"),
      de_carta(
        "702825674595", "Ciudad de M\u00e9xico", 1983L, 817.63,
        "Ciudad de M\u00e9xico, Hidalgo, M\u00e9xico, Morelos, Puebla, Tlaxcala"
      ),
      de_carta("702825674625", "Cuernavaca", 1983L, 1.75, "Morelos, Guerrero, M\u00e9xico, Puebla", "MB"),
      de_carta("702825674885", "Aguascalientes", 1982L, 461.32, aguascalientes)
    )
  )
)
writeLines(
  jsonlite::toJSON(servicio, auto_unbox = TRUE, pretty = TRUE), file.path(destino, "api_productos.json"), useBytes = TRUE
)

# Las rocas de todo el pais estan en otro programa
serie_topografica <- function(clave, titulo, peso, siglas = "MB") {
  ficha(
    clave, paste0("Conjunto de datos vectoriales de la serie topogr\u00e1fica. Escala 1:1 000 000. ", titulo), 2000L,
    "TOPO_1_MILLON/", peso, "1:1 000 000", siglas = siglas
  )
}
servicio$list$mapas <- list(
  ficha(
    "794551207550", "Conjunto nacional de informaci\u00f3n topogr\u00e1fica a escala 1:50 000 2026", 2026L,
    "imagen_cartografica/1_50_000/", 12.86, "1:50 000", siglas = "GB"
  ),
  serie_topografica("702825267827", "Rocas", 28.31),
  serie_topografica("702825267858", "V\u00eda f\u00e9rrea", 782.27, "KB"),
  ficha("702825691332", "Carta Geogr\u00e1fica", 1995L, "caminos/", 3.66, "1:4 000 000", "PDFZIP")
)
writeLines(
  jsonlite::toJSON(servicio, auto_unbox = TRUE, pretty = TRUE), file.path(destino, "api_topografia.json"), useBytes = TRUE
)

message("Muestras de Geologia y Fisiografia en ", destino, ":")
for (archivo in sort(list.files(destino))) {
  message("  ", archivo, " (", file.size(file.path(destino, archivo)), " bytes)")
}
