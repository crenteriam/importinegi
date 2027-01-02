# Genera los archivos de muestra con los que se prueba sig_topo() sin conexion
# (tests/testthat/fixtures/topo).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_topo.R
#
# Requiere el paquete sf y el programa zip.
#
# Los datos son inventados: unos cuantos objetos por capa. Lo que imitan es la forma de los productos de
# Topografia, que se reviso el 29 de diciembre de 2026 y el 1 de enero de 2027 en los archivos del INEGI
# (claude/investigacion-topografia.md): carpetas, nombres de los archivos, nombres y tipos de las
# columnas, marcas y la manera de declarar el texto y las coordenadas.
#
# Productos de todo el pais (producto_<archivo del INEGI>):
#
#   794551207550_s  1:50 000, 2026. Presas, pozos, escuelas en dos capas, localidades y las corrientes
#                   de agua en tres partes, con una columna que el INEGI dejo en algunas capas (fid).
#   794551163047_s  1:50 000, 2025. Presas, localidades y las corrientes, cuya segunda parte usa otra
#                   codificacion. La clave completa de las localidades lleva otro nombre.
#   794551131961_s  1:50 000, 2024. Presas, en una carpeta mas. Le falta el .shx a los pozos.
#   794551091975_s  1:50 000, 2023. Presas, minas, localidades y una parte de las corrientes y de las
#                   curvas, cada una en un zip guardado dentro del producto.
#   794551091968_s  1:250 000, 2023. Presas en dos capas, localidades y curvas de nivel. Los archivos
#                   llevan "250" en el nombre, y las columnas se llaman de otra manera.
#
# Archivos por entidad de la edicion de 2025 (con el nombre que pide la herramienta del INEGI):
#
#   cnit50k_01_shp y cnit50k_32_shp
#                   Aguascalientes y Zacatecas. Una presa y una curva cruzan el limite: cada archivo trae su
#                   parte, con el mismo identificador. Las corrientes y las curvas traen otra columna del
#                   INEGI (fid_db).
#   cnit50k_31_shp  Yucatan. No trae presas.
#   cnit50k_06_shp  Colima. Sus metadatos dicen que es de otra edicion.
#   cnit50k_17_shp  Morelos. Sus metadatos no dicen de que edicion es.
#
# Y api_productos.json, la respuesta del servicio de productos del INEGI con los de todo el pais (1 de enero de
# 2027): los 33, con los campos que lee el paquete.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Este script requiere el paquete sf.")
}
destino <- file.path("tests", "testthat", "fixtures", "topo")
dir.create(destino, recursive = TRUE, showWarnings = FALSE)
destino <- normalizePath(destino)

# Todas las capas declaran las mismas coordenadas geograficas
proyeccion <- paste0(
  'GEOGCS["GCS_Mexico_ITRF2008",DATUM["D_Mexico_ITRF2008",SPHEROID["GRS_1980",6378137.0,298.257222101]],',
  'PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]]'
)

# Geometrias, en grados -----------------------------------------------------------------------

puntos <- function(x, y) {
  sf::st_sfc(Map(function(a, b) sf::st_point(c(a, b)), x, y))
}
# Cada linea va de un punto al siguiente de su lista
lineas <- function(...) {
  sf::st_sfc(lapply(list(...), function(xy) sf::st_linestring(matrix(xy, ncol = 2, byrow = TRUE))))
}
cuadros <- function(x, y, lado = 0.01) {
  sf::st_sfc(Map(function(a, b) {
    orilla <- rbind(c(a, b), c(a, b + lado), c(a + lado, b + lado), c(a + lado, b), c(a, b))
    sf::st_polygon(list(orilla))
  }, x, y))
}
capa <- function(atributos, geometrias) {
  sf::st_sf(atributos, geometry = geometrias, stringsAsFactors = FALSE)
}
datos <- function(...) {
  data.frame(..., stringsAsFactors = FALSE)
}

# Escritura -----------------------------------------------------------------------------------

# Escribe un shapefile. `cpg` es la codificacion que declara, de las tres maneras en que lo hace el INEGI:
# "88591" (casi todas las capas), "ISO 88591" y "UTF-8".
escribir_capa <- function(carpeta, nombre, tabla, cpg = "88591") {
  codificacion <- if (cpg == "UTF-8") "UTF-8" else "ISO-8859-1"
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  base <- file.path(carpeta, nombre)
  # El INEGI escribe en minusculas los nombres de las columnas
  names(tabla) <- tolower(names(tabla))
  sf::st_geometry(tabla) <- "geometry"
  # sf avisa que la capa no tiene proyeccion: el .prj se escribe despues
  suppressMessages(sf::st_write(
    tabla, paste0(base, ".shp"), quiet = TRUE, layer_options = paste0("ENCODING=", codificacion)
  ))
  cat(proyeccion, file = paste0(base, ".prj"))
  cat(cpg, file = paste0(base, ".cpg"))
  conexion <- file(paste0(base, ".dbf"), open = "r+b")
  on.exit(close(conexion))
  seek(conexion, where = 29, rw = "write")
  writeBin(as.raw(0), conexion)
  invisible(base)
}
temporal <- function() {
  carpeta <- tempfile("muestra_topo_")
  dir.create(carpeta)
  carpeta
}
# El programa zip guarda sin comprimir los archivos que ya son un zip, como el INEGI
comprimir <- function(carpeta, zip) {
  unlink(zip)
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(zip, sort(list.files(".", recursive = TRUE)), flags = "-6Xq")
  invisible(zip)
}
empacar <- function(nombre, escribir) {
  carpeta <- temporal()
  on.exit(unlink(carpeta, recursive = TRUE))
  escribir(carpeta)
  comprimir(carpeta, file.path(destino, paste0(nombre, ".zip")))
}
producto <- function(clave, escribir) {
  empacar(paste0("producto_", clave, "_s"), escribir)
}
# Archivos que no se descargan. Su contenido no se comprime: son numeros que parecen al azar, siempre
# los mismos
relleno <- function(carpeta, archivo, bytes = 2500) {
  ruta <- file.path(carpeta, archivo)
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  numeros <- Reduce(function(anterior, i) (anterior * 75 + 74) %% 65537, seq_len(bytes), 7919, accumulate = TRUE)
  writeBin(as.raw(numeros[-1] %% 256), ruta)
}

# Columnas de la escala 1:50 000 -----------------------------------------------------------------

objetos <- function(id, objeto, ..., clase = "Servicios e instalaciones") {
  datos(ID = id, NOM_OBJ = objeto, CODIGO = 1100L, CALIF_POS = "Definida", ..., CLASE_GEO = clase)
}
presas <- function() {
  objetos(
    c(101L, 102L, 103L), "Presa", CONDICION = c("En operaci\u00f3n", "En operaci\u00f3n", "Fuera de uso"),
    NOM_GEO = c("Plutarco El\u00edas Calles", "N/D", "El Ni\u00e1gara"), NOM_CONO = c("N/D", "N/D", "N/A")
  )
}
lineas_presas <- function() {
  lineas(
    c(-102.41, 22.14, -102.40, 22.15), c(-102.30, 21.90, -102.29, 21.90), c(-102.37, 21.78, -102.36, 21.79, -102.35, 21.79)
  )
}
# Aguascalientes: dos poligonos con la poblacion de la misma localidad, otra con 0 y una sin clave
localidades <- function(entidad, completa = NULL) {
  tabla <- objetos(
    201:206, "Localidad", ENTIDAD = c("01", "01", "01", "14", "14", "01"),
    CVE_MUN = c("001", "001", "003", "015", "039", "N/A"), CVE_LOC = c("0001", "0001", "0001", "0001", "0001", "N/A"),
    TIPO = c("Urbana", "Urbana", "Urbana", "Urbana", "Urbana", "Rural"),
    NOM_GEO = c("Aguascalientes", "Aguascalientes", "Calvillo", "Autl\u00e1n de Navarro", "Guadalajara", "N/D"),
    NOM_CONO = "N/D", NUM_HAB = c(863893L, 863893L, 21407L, 0L, 1385629L, 12L), clase = "Localidades"
  )
  names(tabla)[names(tabla) == "ENTIDAD"] <- entidad
  if (!is.null(completa)) {
    clave <- paste0(tabla[[entidad]], tabla$CVE_MUN, tabla$CVE_LOC)
    tabla[[completa]] <- ifelse(tabla$CVE_MUN == "N/A", "N/A", clave)
  }
  tabla
}
cuadros_localidades <- function() {
  cuadros(c(-102.30, -102.28, -102.72, -104.37, -103.35, -102.10), c(21.88, 21.90, 21.85, 19.77, 20.67, 21.99))
}
minas <- function() {
  objetos(701:702, "Mina", NOM_GEO = c("La Ca\u00f1ada", "N/D"), NOM_CONO = "N/D", clase = "Industria")
}
corrientes <- function(id, termino, nombre) {
  tabla <- objetos(
    id, "Corriente de agua", CONDICION = "Intermitente", NOM_GEO = nombre, NOM_CONO = "N/D", clase = "Rasgos hidrogr\u00e1ficos"
  )
  cbind(tabla, datos(TERM_GEN = termino))
}
partes_corrientes <- function() {
  list(
    capa(corrientes(501:502, "Arroyo", "N/D"), lineas(c(-102.5, 21.9, -102.4, 21.95), c(-102.4, 21.95, -102.3, 21.9))),
    capa(corrientes(503L, "R\u00edo", "R\u00edo San Pedro"), lineas(c(-102.3, 22.0, -102.35, 21.7))),
    capa(
      corrientes(504:505, c("Arroyo", "R\u00edo"), c("La Ca\u00f1ada", "R\u00edo Lerma")),
      lineas(c(-101, 20.5, -101.1, 20.6), c(-101.9, 20.3, -102, 20.4, -102.1, 20.4))
    )
  )
}

# Productos de todo el pais -----------------------------------------------------------------------

producto("794551207550", function(carpeta) {
  de <- file.path(carpeta, "conjunto_de_datos")
  escribir <- function(nombre, tabla, ...) escribir_capa(de, nombre, tabla, ...)
  escribir("presa_l", capa(presas(), lineas_presas()))
  escribir("pozo_p", capa(
    objetos(
      301:304, "Pozo", CONDICION = c("En operaci\u00f3n", "En operaci\u00f3n", "N/D", "En construcci\u00f3n"),
      TIPO = c("Agua", "Petr\u00f3leo", "Agua", "Gas"), NOM_GEO = c("N/D", "Ek Balam", "Tres Mar\u00edas", "N/D"), NOM_CONO = "N/D"
    ),
    puntos(c(-102.3, -92.1, -99.2, -97.5), c(21.9, 19.4, 19.05, 25.8))
  ))
  escribir("escuela_a", capa(
    objetos(401:402, "Escuela", TIPO = c("Primaria", "Superior"), NOM_GEO = c("Benito Ju\u00e1rez", "N/D"), NOM_CONO = "N/D"),
    cuadros(c(-102.3, -99.18), c(21.88, 19.32), 0.001)
  ), "ISO 88591")
  escribir("escuela_p", capa(
    objetos(411:413, "Escuela", TIPO = "Preescolar", NOM_GEO = c("N/D", "Sor Juana", "Ni\u00f1os H\u00e9roes"), NOM_CONO = "N/D"),
    puntos(c(-102.31, -99.2, -103.3), c(21.87, 19.3, 20.6))
  ), "ISO 88591")
  escribir("localidad_a", capa(localidades("CVE_ENT", "CVEGEO"), cuadros_localidades()))
  for (i in 1:3) {
    parte <- partes_corrientes()[[i]]
    escribir(paste0("corriente_ag_l_", i), cbind(datos(FID = parte$ID - 500L), parte), "UTF-8")
  }
  relleno(carpeta, "metadatos/metadatos.txt")
})
producto("794551163047", function(carpeta) {
  de <- file.path(carpeta, "conjunto_de_datos")
  escribir <- function(nombre, tabla, ...) escribir_capa(de, nombre, tabla, ...)
  escribir("presa_l", capa(presas(), lineas_presas()), "UTF-8")
  escribir("localidad_a", capa(localidades("CVE_ENT", "CVE_GEO"), cuadros_localidades()), "ISO 88591")
  for (i in 1:3) {
    escribir(paste0("corriente_ag_l_", i), partes_corrientes()[[i]], if (i == 2) "ISO 88591" else "UTF-8")
  }
  relleno(carpeta, "metadatos/metadatos.txt")
})
producto("794551131961", function(carpeta) {
  de <- file.path(carpeta, "794551131961_shp", "conjuntonacional2024_shp", "conjunto_de_datos")
  escribir_capa(de, "presa_l", capa(presas(), lineas_presas()))
  escribir_capa(de, "pozo_p", capa(objetos(301L, "Pozo", TIPO = "Agua"), puntos(-102.3, 21.9)))
  unlink(file.path(de, "pozo_p.shx"))
  relleno(carpeta, "794551131961_shp/conjuntonacional2024_shp/metadatos/metadatos.txt")
})
producto("794551091975", function(carpeta) {
  de <- file.path(carpeta, "794551091975_s", "conjuntonacional_shp", "conjunto_de_datos")
  escribir <- function(nombre, tabla, ...) escribir_capa(de, nombre, tabla, ...)
  escribir("presa_l", capa(presas(), lineas_presas()))
  escribir("mina_p", capa(cbind(datos(FID = 1:2), minas()), puntos(c(-102.3, -105.4), c(22.0, 26.9))), "UTF-8")
  escribir("localidad_a", capa(localidades("CVE_EDO"), cuadros_localidades()))
  # Los nombres de estos dos zip son los del INEGI
  dentro <- temporal()
  escribir_capa(dentro, "corriente_ag_l_1", capa(corrientes(501L, "Arroyo", "N/D"), lineas(c(-102.5, 21.9, -102.4, 21.95))))
  comprimir(dentro, file.path(de, "corriente_ag_L_1,zip.zip"))
  file.copy(file.path(de, "corriente_ag_L_1,zip.zip"), file.path(de, "curva_nivel_l_1.zip"))
  unlink(dentro, recursive = TRUE)
  relleno(carpeta, "794551091975_s/conjuntonacional_shp/metadatos/metadatos.txt")
})
producto("794551091968", function(carpeta) {
  de <- file.path(carpeta, "conjuntonacional_shp", "conjunto_de_datos")
  escribir <- function(nombre, tabla) escribir_capa(de, nombre, tabla)
  objetos_250 <- function(id, objeto, ...) {
    datos(IDENTIFICA = id, GEOGRAFICO = objeto, CALI_REPR = "Definida", ..., CODIGO = 6770L)
  }
  escribir("presa250_l", capa(
    objetos_250(1:2, "Presa", NOMBRE = c("Plutarco El\u00edas Calles", "Ninguno"), CONDICION = "En operaci\u00f3n"),
    lineas(c(-102.41, 22.14, -102.40, 22.15), c(-102.37, 21.78, -102.35, 21.79))
  ))
  escribir("presa250_p", capa(
    objetos_250(3L, "Presa", NOMBRE = "Ninguno", CONDICION = "Fuera de uso"), puntos(-102.3, 21.9)
  ))
  escribir("localidad250_a", capa(
    objetos_250(
      11:13, "Localidad", CVE_EDO = c("19", "19", "14"), CVE_MUN = c("039", "039", "121"), CVE_LOC = c("0001", "0001", "0021"),
      NUM_HAB = c(1142952L, 1142952L, 2912L), NOMBRE = c("Monterrey", "Monterrey", "El Rinc\u00f3n"),
      TIPO = c("Urbana", "Urbana", "Urbana")
    ),
    cuadros(c(-100.3, -100.35, -102.4), c(25.67, 25.7, 21.0))
  ))
  escribir("curva_nivel250_l", capa(
    objetos_250(21:22, "Curva de nivel", ALTURA = c(1900L, 2000L), TIPO = "Ordinaria"),
    lineas(c(-102.5, 21.9, -102.4, 21.95, -102.3, 21.9), c(-102.5, 22.0, -102.4, 22.05))
  ))
  relleno(carpeta, "conjuntonacional_shp/metadatos/metadatos.txt")
})

# Archivos por entidad ---------------------------------------------------------------------------

metadatos <- function(carpeta, edicion) {
  dir.create(file.path(carpeta, "metadatos"))
  titulo <- paste0("Conjunto nacional de informaci\u00f3n topogr\u00e1fica a escala 1:50 000", if (!is.null(edicion)) paste0(", ", edicion))
  writeLines(
    enc2utf8(c("Identification_Information:", paste0("Title: ", titulo), "Language: es")),
    file.path(carpeta, "metadatos", "metadatos_cni_topo_1_50.txt"), useBytes = TRUE
  )
  # El otro es mas largo, y su titulo lleva un texto al final
  writeLines(
    enc2utf8(c(paste0("1.1 T\u00edtulo del conjunto de datos espaciales o producto: ", titulo, ". (Recorte de informaci\u00f3n)"), rep("1.2 Prop\u00f3sito: ...", 200))),
    file.path(carpeta, "metadatos", "metadato_conjunto_nacional_escala_1_50000.txt"), useBytes = TRUE
  )
}
entidad <- function(clave, escribir, edicion = 2025) {
  empacar(paste0("cnit50k_", clave, "_shp"), function(carpeta) {
    relleno(carpeta, "diccionario_de_datos/ddtopografico50k_v2022.pdf")
    escribir(function(nombre, tabla) {
      escribir_capa(file.path(carpeta, "conjunto_de_datos"), nombre, tabla)
    })
    metadatos(carpeta, edicion)
  })
}
curvas <- function(id, altitud) {
  tabla <- objetos(id, "Curva de nivel", TIPO = "Regular", clase = "Rasgos orogr\u00e1ficos")
  cbind(tabla, datos(ELEVACION = altitud, FID_DB = id + 9000L))
}
entidad("01", function(escribir) {
  # La presa 103 cruza el limite con Zacatecas
  escribir("presa_l", capa(
    presas(),
    lineas(c(-102.41, 22.14, -102.40, 22.15), c(-102.30, 21.90, -102.29, 21.90), c(-102.37, 21.78, -102.36, 21.79))
  ))
  escribir("curva_nivel_l", capa(curvas(601:602, c(1900L, 1910L)), lineas(
    c(-102.5, 21.9, -102.4, 21.95), c(-102.5, 22.0, -102.4, 22.05)
  )))
  escribir("corriente_ag_l", capa(
    cbind(corrientes(c(501L, 503L), c("Arroyo", "R\u00edo"), c("N/D", "R\u00edo San Pedro")), datos(FID_DB = c("11", "12"))),
    lineas(c(-102.5, 21.9, -102.4, 21.95), c(-102.3, 22.0, -102.35, 21.7))
  ))
  # En los archivos por entidad, la clave todavia se llama CVE_EDO. Trae una localidad del vecino
  tabla <- localidades("CVE_EDO", "CVE_GEO")
  tabla$CVE_EDO[4] <- "32"
  escribir("localidad_a", capa(tabla, cuadros_localidades()))
})
entidad("32", function(escribir) {
  escribir("presa_l", capa(
    objetos(c(103L, 104L), "Presa", CONDICION = "Fuera de uso", NOM_GEO = c("El Ni\u00e1gara", "N/D"), NOM_CONO = c("N/A", "N/D")),
    lineas(c(-102.36, 21.79, -102.35, 21.79), c(-103.1, 22.8, -103.0, 22.8))
  ))
  escribir("curva_nivel_l", capa(curvas(602L, 1910L), lineas(c(-102.4, 22.05, -102.3, 22.1))))
})
entidad("31", function(escribir) {
  escribir("curva_nivel_l", capa(curvas(603L, 20L), lineas(c(-89.6, 20.3, -89.5, 20.35))))
})
entidad("06", edicion = 2026, function(escribir) {
  escribir("presa_l", capa(
    objetos(105L, "Presa", CONDICION = "En operaci\u00f3n", NOM_GEO = "N/D", NOM_CONO = "N/D"),
    lineas(c(-103.9, 19.2, -103.8, 19.2))
  ))
})
entidad("17", edicion = NULL, function(escribir) {
  escribir("presa_l", capa(
    objetos(106L, "Presa", CONDICION = "En operaci\u00f3n", NOM_GEO = "N/D", NOM_CONO = "N/D"),
    lineas(c(-99.1, 18.7, -99.0, 18.7))
  ))
})

# Servicio de productos ----------------------------------------------------------------------------

ficha <- function(clave, titulo, edicion, escala, carpeta, formatos, serie = "") {
  terminacion <- c(SHP = "_s.zip", GPKG = "_gpk.zip", PDF = ".pdf")
  list(
    key = clave, titulo = titulo, entidad = "Estados Unidos Mexicanos", edicion = edicion, escala = escala, serie = serie,
    formatos = lapply(names(formatos), function(extension) {
      peso <- strsplit(formatos[[extension]], " ", fixed = TRUE)[[1]]
      list(
        extension = extension, siglas = peso[2], peso = as.numeric(peso[1]),
        url = list(valor = paste0(
          "/contenidos/productos/prod_serv/contenidos/espanol/bvinegi/productos/geografia/", carpeta, "/", clave,
          terminacion[[extension]]
        ))
      )
    })
  )
}
conjunto <- function(clave, titulo, edicion, shp, gpkg = NULL, escala = "1:50 000", serie = "") {
  carpeta <- paste0("imagen_cartografica/", gsub("[: ]", "_", escala))
  ficha(clave, titulo, edicion, escala, carpeta, c(list(SHP = shp), if (!is.null(gpkg)) list(GPKG = gpkg)), serie)
}
nacional <- "Conjunto nacional de informaci\u00f3n topogr\u00e1fica a escala 1:50 000"
del_millon <- c(
  "702825267643" = "Acueducto |241.53 KB", "702825267650" = "Aeropuerto|10.17 KB", "702825267667" = "Canal|486.76 KB",
  "702825267674" = "Carretera|7.64 MB", "702825267681" = "Conducto|170.47 KB", "702825267698" = "Corriente agua|5.91 MB",
  "702825267704" = "Cuerpos agua|1.81 MB", "702825267711" = "Curvas nivel|51.98 MB",
  "702825267728" = "Entrada gruta|8.66 KB", "702825267735" = "Faro|11.9 KB",
  "702825267742" = "L\u00ednea transmisi\u00f3n|189.46 KB", "702825267759" = "Localidad urbana|768.38 KB",
  "702825267766" = "Mex nomgeo i92|79.15 KB", "702825267773" = "Mex toponloc i92|158.63 KB",
  "702825267780" = "Planta generadora|10.23 KB", "702825267797" = "Presa l\u00ednea|19.14 KB",
  "702825267803" = "Puente|15.74 KB", "702825267810" = "Rasgo arqueol\u00f3gico|11.77 KB", "702825267827" = "Rocas|28.31 MB",
  "702825267834" = "Ruta embarcaci\u00f3n|11.88 KB", "702825267841" = "Vegetaci\u00f3n densa|2.87 MB",
  "702825267858" = "V\u00eda f\u00e9rrea|782.27 KB"
)
en_papel <- function(clave, edicion, pdf, titulo = "Carta Geogr\u00e1fica", carpeta = "caminos") {
  ficha(clave, titulo, edicion, "1:4 000 000", carpeta, list(PDF = pdf))
}
mapas <- c(
  list(
    conjunto("794551207550", paste(nacional, "2026"), 2026L, "12.86 GB", "13.41 GB"),
    conjunto("794551163047", paste0(nacional, ", 2025"), 2025L, "13.37 GB", "13.88 GB"),
    conjunto("794551131961", paste0(nacional, ", 2024"), 2024L, "12.83 GB", "13.39 GB"),
    conjunto(
      "794551091968", "Conjunto Nacional de Datos Topogr\u00e1ficos a escala 1:250 000", 2023L, "1.48 GB", "1.55 GB",
      "1:250 000"
    ),
    conjunto(
      "794551091975", "Conjunto Nacional de Informaci\u00f3n Topogr\u00e1fica a Escala 1:50 000", 2023L, "12.47 GB", "13 GB"
    ),
    conjunto(
      "889463858553", "Conjunto Nacional de Informaci\u00f3n Topogr\u00e1fica a Escala 1:50 000, 1968-2018", 2023L, "25.48 GB",
      "13.19 GB"
    ),
    conjunto("889463835585", paste(
      "Continuo Nacional de las 5 Capas Actualizadas de Informaci\u00f3n Topogr\u00e1fica a Escala 1:50 000 Serie III 2013-2018"
    ), 2021L, "1.05 GB", serie = "III")
  ),
  lapply(names(del_millon), function(clave) {
    partes <- strsplit(del_millon[[clave]], "|", fixed = TRUE)[[1]]
    ficha(
      clave, paste0("Conjunto de datos vectoriales de la serie topogr\u00e1fica. Escala 1:1 000 000. ", partes[1]), 2000L,
      "1:1 000 000", "TOPO_1_MILLON", list(SHP = partes[2])
    )
  }),
  list(
    en_papel("702825691332", 1995L, "3.66 MB"), en_papel("702825691714", 1995L, "5.86 MB"),
    en_papel(
      "702825691646", 1995L, "4.45 MB", "Carta Geogr\u00e1fica, Orohidrograf\u00eda, Estados Unidos Mexicanos",
      "imagen_cartografica/1_4_000_000"
    ),
    en_papel("702825691226", 1982L, "11.69 MB")
  )
)
writeLines(
  jsonlite::toJSON(list(success = TRUE, list = list(columnas = list(), mapas = mapas)), auto_unbox = TRUE, pretty = TRUE),
  file.path(destino, "api_productos.json"), useBytes = TRUE
)

message("Muestras de Topografia en ", destino, ":")
for (archivo in sort(list.files(destino))) {
  message("  ", archivo, " (", file.size(file.path(destino, archivo)), " bytes)")
}
