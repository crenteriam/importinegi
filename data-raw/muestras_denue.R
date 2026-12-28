# Genera los archivos de muestra con los que se prueban denue_tablas() y
# denue_mapas() sin conexion (tests/testthat/fixtures/denue).
#
# Uso, desde la carpeta raiz del paquete (requiere sf y el programa zip):
#
#   Rscript data-raw/muestras_denue.R
#
# Los establecimientos son inventados, porque los del INEGI traen telefonos y
# correos. Lo que imitan es la forma de los archivos del DENUE, que se reviso el
# 25 de diciembre de 2026: nombres y orden de las columnas, archivos del zip,
# codificacion del texto, forma de escribir las claves y defectos conocidos. Cada
# establecimiento es el mismo en el CSV y en el SHP, y en el archivo de su entidad
# y en el de su actividad.
#
# CSV:
#
#   01_2010        24 columnas, con titulos largos. Latin-1.
#   06_2011        30 columnas.  32_2011  Zacatecas: el archivo de 2010.
#   06_2012        47 columnas, con dos titulos cambiados ("Extension 1" y
#   07_2012        "Numero de telefono 2"). El nombre de la actividad trae cuatro
#                  niveles del clasificador, rellenos con espacios.
#   14_2012        Esos dos titulos estan bien y en otro orden, y los de la latitud y
#                  la longitud estan cambiados. Claves sin ceros.
#   12_2012        Como el anterior, con la latitud y la longitud bien, y sin los
#                  nombres de las areas, de la actividad y del estrato.
#   06_2013        44 columnas (octubre de 2013).
#   01_25022015    41 columnas, titulos largos, UTF-8 con marca de orden de bytes.
#   11_25022015    Las mismas columnas con los nombres cortos.
#   17_0318        Tambien.
#   00_51_0116     Por actividad: al encabezado le falta el salto de linea.
#   01_1119        Las claves perdieron los ceros. Su SHP no se puede usar.
#   14_0524        42 columnas, con la CLEE. Unas letras perdieron la mitad al codificarse
#                  dos veces.
#   01, 02, 06, 14, 15_1, 15_2 y 00_61   Edicion mas reciente (11/2026), sin fecha
#                  en el nombre: 43 columnas en mayusculas.
#   siguiente_01   La edicion que ocupara esa direccion despues (05/2027).
#   metadatos_modificado y metadatos_publicado   Solo los metadatos: con el titulo de
#                  otra edicion y la fecha correcta, y sin ninguna de las dos.
#
# SHP:
#
#   01_2010, 06_2011 y 32_2011   Conica Conforme de Lambert, escrita de dos maneras,
#                  con el campo OID.
#   15_2010        El nombre de la capa tiene un acento en la pagina de codigos de DOS.
#   06_2012, 06_2013   Campos en minusculas.
#   05_2012        Los campos son los titulos del CSV cortados a diez bytes.
#   12_2012        La longitud antes que la latitud, y sin descripcion del estrato.
#   01_25022015    UTF-8 sin declararlo, con el estrato cortado a 15 bytes y un
#                  texto cortado a la mitad de una letra con acento.
#   16_1117        Dos versiones de la capa.
#   17_0318        El texto se codifico dos veces y las "A" y las "I" mayusculas con acento
#                  perdieron la mitad.
#   11_1119        LATITUD y LONGITUD dañadas; la geometria esta bien. Con el campo oid.
#   01, 06 y 00_61   Edicion mas reciente, en Latin-1, con el datum escrito de dos
#                  maneras.
#   02             Todos los puntos en un mismo lugar: un defecto que hoy solo tiene
#                  un archivo de noviembre de 2019.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path("tests", "testthat", "fixtures", "denue")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)

separar <- function(texto) strsplit(trimws(gsub("[ \n]+", " ", texto)), " ", fixed = TRUE)[[1]]
titulos <- function(texto) trimws(strsplit(gsub("\n *", " ", trimws(texto)), "|", fixed = TRUE)[[1]])

# Establecimientos ---------------------------------------------------------------------

columnas <- separar("ID CLEE NOM_ESTAB RAZ_SOCIAL CODIGO_ACT NOMBRE_ACT PER_OCU TIPO_VIAL NOM_VIAL TIPO_V_E_1 NOM_V_E_1
  TIPO_V_E_2 NOM_V_E_2 TIPO_V_E_3 NOM_V_E_3 NUMERO_EXT LETRA_EXT EDIFICIO EDIFICIO_E NUMERO_INT LETRA_INT TIPO_ASENT
  NOMB_ASENT TIPOCENCOM NOM_CENCOM NUM_LOCAL COD_POSTAL CVEGEO CVE_ENT ENTIDAD CVE_MUN MUNICIPIO CVE_LOC LOCALIDAD
  CVE_AGEB CVE_MZA TELEFONO CORREOELEC WWW TIPOUNIECO LATITUD LONGITUD FECHA_ALTA")
stopifnot(length(columnas) == 43)

entidades <- utils::read.table(header = TRUE, stringsAsFactors = FALSE, colClasses = "character", text = "
  clave entidad municipio cp lat lon
  01 AGUASCALIENTES AGUASCALIENTES 20276 21.88 -102.29
  02 'BAJA CALIFORNIA' MEXICALI 21100 32.62 -115.45
  05 'COAHUILA DE ZARAGOZA' SALTILLO 25000 25.42 -101.00
  06 COLIMA COLIMA 28000 19.24 -103.72
  07 CHIAPAS 'TUXTLA GUTIERREZ' 29000 16.75 -93.11
  11 GUANAJUATO GUANAJUATO 36000 21.02 -101.26
  12 GUERRERO CHILPANCINGO 39000 17.55 -99.50
  14 JALISCO GUADALAJARA 44100 20.67 -103.35
  15 'MEXICO' TOLUCA 50000 19.29 -99.65
  16 'MICHOACAN DE OCAMPO' MORELIA 58000 19.70 -101.19
  17 MORELOS CUERNAVACA 62000 18.92 -99.23
  32 ZACATECAS ZACATECAS 98000 22.77 -102.57")

actividades <- data.frame(
  codigo = c("461110", "611112", "722513", "611121", "811211", "517311", "931210", "464111"),
  nombre = c(
    "Comercio al por menor en tiendas de abarrotes, ultramarinos y miscel\u00e1neas",
    "Escuelas de educaci\u00f3n preescolar del sector p\u00fablico",
    "Restaurantes con servicio de preparaci\u00f3n de antojitos",
    "Escuelas de educaci\u00f3n primaria del sector privado",
    "Reparaci\u00f3n y mantenimiento de equipo electr\u00f3nico de uso dom\u00e9stico",
    "Operadores de servicios de telecomunicaciones al\u00e1mbricas",
    "Administraci\u00f3n p\u00fablica en general",
    "Farmacias sin minis\u00faper"
  ),
  estab = c(
    "ABARROTES \u201cLA MUESTRA\u201d", "JARD\u00cdN DE NI\u00d1OS EJEMPLO", "ANTOJITOS DO\u00d1A PRUEBA, S. A.", "COLEGIO INVENTADO",
    "TALLER EL \"SIMULACRO\"", "TELECOMUNICACIONES FICTICIAS", "OFICINA P\u00daBLICA DE MUESTRA", "FARMACIA IMAGINARIA"
  ),
  estrato = c(1, 2, 3, 4, 1, 6, 7, 5),
  stringsAsFactors = FALSE
)
estratos <- c(
  "0 a 5 personas", "6 a 10 personas", "11 a 30 personas", "31 a 50 personas", "51 a 100 personas",
  "101 a 250 personas", "251 y m\u00e1s personas"
)

# `n` establecimientos de una entidad, con las 43 columnas de la edicion mas
# reciente. `desde` separa las dos partes de una entidad.
establecimientos <- function(clave, n = 8, desde = 0) {
  propia <- entidades[entidades$clave == clave, ]
  i <- seq_len(n) + desde
  tipo <- (i - 1) %% nrow(actividades) + 1
  veces <- function(...) rep(c(...), length.out = n)
  numero <- as.integer(clave) * 1000L + i
  municipio <- veces("001", "007")
  localidad <- veces("0001", "0159")
  ageb <- veces("033A", "0121")
  manzana <- veces("002", "017", "031")
  datos <- data.frame(
    ID = numero,
    CLEE = sprintf("%s%s%s%09d00000000000", clave, municipio, substr(actividades$codigo[tipo], 1, 2), numero),
    NOM_ESTAB = paste(actividades$estab[tipo], i),
    RAZ_SOCIAL = veces(NA, "SERVICIOS DE EDUCACI\u00d3N DE MUESTRA", NA, "INVENTOS, S.C.", "N/A"),
    CODIGO_ACT = actividades$codigo[tipo],
    NOMBRE_ACT = actividades$nombre[tipo],
    PER_OCU = estratos[actividades$estrato[tipo]],
    TIPO_VIAL = veces("CALLE", "AVENIDA", "NINGUNO"),
    NOM_VIAL = veces("H\u00c9ROE DE PRUEBA", "DE LA MUESTRA", "NINGUNO"),
    TIPO_V_E_1 = veces("CALLE", NA), NOM_V_E_1 = veces("UNO", NA),
    TIPO_V_E_2 = veces("CALLE", NA), NOM_V_E_2 = veces("DOS", NA),
    TIPO_V_E_3 = veces("CALLE", NA), NOM_V_E_3 = veces("TRES", NA),
    NUMERO_EXT = veces("101", "0", "SN"), LETRA_EXT = veces(NA, "SN"), EDIFICIO = NA_character_, EDIFICIO_E = "PB",
    NUMERO_INT = "0", LETRA_INT = NA_character_, TIPO_ASENT = veces("COLONIA", "FRACCIONAMIENTO"),
    NOMB_ASENT = veces("CENTRO", "LAS MUESTRAS", "NULL"),
    TIPOCENCOM = veces(NA, "MERCADO P\u00daBLICO"), NOM_CENCOM = veces(NA, "MERCADO DE EJEMPLO"), NUM_LOCAL = NA_character_,
    COD_POSTAL = propia$cp,
    CVEGEO = paste0(clave, municipio, localidad, ageb, manzana),
    CVE_ENT = clave, ENTIDAD = propia$entidad, CVE_MUN = municipio, MUNICIPIO = propia$municipio,
    CVE_LOC = localidad, LOCALIDAD = veces(propia$municipio, "EJIDO DE MUESTRA"),
    CVE_AGEB = ageb, CVE_MZA = manzana,
    # Numeros ficticios
    TELEFONO = veces(sprintf("55555501%02d", i %% 100), NA), CORREOELEC = veces(NA, "MUESTRA@EJEMPLO.MX"),
    WWW = veces(NA, NA, "WWW.EJEMPLO.MX"), TIPOUNIECO = veces("Fijo", "Fijo", "Semifijo"),
    LATITUD = round(as.numeric(propia$lat) + i / 1000 + 0.00012345, 8),
    LONGITUD = round(as.numeric(propia$lon) - i / 1000 - 0.00054321, 8),
    FECHA_ALTA = veces("2010-07", "2019-11", "2024-11"),
    stringsAsFactors = FALSE
  )
  stopifnot(identical(names(datos), columnas))
  datos
}

# Formas de los archivos ---------------------------------------------------------------

# Columnas de cada edicion anterior, con el nombre que les da el paquete, sus
# titulos en el CSV y sus nombres en el SHP, en el orden de los archivos.
formas <- list(
  `2010` = list(
    columnas = separar("NOM_ESTAB RAZ_SOCIAL CODIGO_ACT NOMBRE_ACT PER_OCU NOM_VIAL NUMERO_EXT EDIFICIO NUMERO_INT
      NOMB_ASENT NOM_CENCOM NUM_LOCAL COD_POSTAL ENTIDAD MUNICIPIO LOCALIDAD AGEB MANZANA TELEFONO CORREOELEC WWW
      TIPOUNIECO LATITUD LONGITUD"),
    titulos = titulos("Nombre de la Unidad Econ\u00f3mica|Raz\u00f3n social|C\u00f3digo de la clase de actividad|
      Nombre de la clase de actividad|Personal ocupado (estrato)|Calle, avenida, andador, carretera, manzana u otro|
      N\u00famero exterior o km|Edificio, piso o nivel|N\u00famero o letra interior|
      Colonia, fraccionamiento, unidad habitacional o barrio|Corredor industrial, centro comercial o mercado p\u00fablico|
      N\u00famero de local|C\u00f3digo Postal|Entidad federativa|Municipio|Localidad|\u00c1rea geoestad\u00edstica b\u00e1sica|
      Manzana|N\u00famero de tel\u00e9fono|Correo electr\u00f3nico|Sitio en Internet|Tipo de unidad econ\u00f3mica|Latitud|
      Longitud"),
    campos = separar("NOM_ESTAB NOM_PROPIE CLASE_ACT DESC_ACT PERS_OCUP CALLE NUMERO_EXT EDIFICIO NUMERO_INT COLONIA
      CENTRO_COM NUM_LOCAL COD_POSTAL ENTIDAD MUNICIPIO LOCALIDAD AGEB MANZANA TELEFONO CORREOELEC WWW TIPO_ESTAB
      LATITUD LONGITUD")
  ),
  `2011` = list(
    columnas = separar("NOM_ESTAB RAZ_SOCIAL CODIGO_ACT NOMBRE_ACT PER_OCU TIPO_VIAL NOM_VIAL NUMERO_EXT EDIFICIO
      NUMERO_INT NOMB_ASENT NOM_CENCOM NUM_LOCAL COD_POSTAL CVE_ENT ENTIDAD CVE_MUN MUNICIPIO CVE_LOC LOCALIDAD AGEB
      MANZANA TELEFONO CORREOELEC WWW TIPOUNIECO FECHA_ALTA ESTATUS LATITUD LONGITUD"),
    titulos = titulos("Nombre de la Unidad Econ\u00f3mica|Raz\u00f3n social|C\u00f3digo de la clase de actividad|
      Nombre de la clase de actividad|Personal ocupado (estrato)|Tipo de vialidad|Nombre de la vialidad|
      N\u00famero exterior o km|Edificio, piso o nivel|N\u00famero o letra interior|Tipo y nombre del asentamiento humano|
      Corredor industrial, centro comercial o mercado p\u00fablico|N\u00famero de local|C\u00f3digo postal|
      Clave Entidad federativa|Entidad federativa|Clave Municipio|Municipio|Clave Localidad|Localidad|
      \u00c1rea geoestad\u00edstica b\u00e1sica|Manzana|N\u00famero de tel\u00e9fono|Correo electr\u00f3nico|Sitio en Internet|
      Tipo de unidad econ\u00f3mica|Fecha de incorporaci\u00f3n al DENUE|Estatus de actualizaci\u00f3n|Latitud|Longitud"),
    campos = separar("NOM_ESTAB NOM_PROPIE CLASE_ACT DESC_ACT PERS_OCUP TIPO_CALLE CALLE NUMERO_EXT EDIFICIO NUMERO_INT
      COLONIA CENTRO_COM NUM_LOCAL COD_POSTAL CVE_EDO ENTIDAD CVE_MUN MUNICIPIO CVE_LOC LOCALIDAD AGEB MANZANA TELEFONO
      CORREOELEC WWW TIPO_ESTAB ALTA ESTATUS LATITUD LONGITUD")
  ),
  # Los titulos del segundo telefono y de la primera extension estan cambiados,
  # como en los archivos de 30 entidades
  `2012` = list(
    columnas = separar("D_LLAVE NIC NOP CVE_ENT ENTIDAD CVE_MUN MUNICIPIO CVE_LOC LOCALIDAD AGEB MANZANA NOM_ESTAB
      RAZ_SOCIAL TIPO_VIAL NOM_VIAL TIPO_V_E_1 NOM_V_E_1 TIPO_V_E_2 NOM_V_E_2 TIPO_V_E_3 NOM_V_E_3 NUMERO_EXT EDIFICIO
      NUMERO_INT TIPO_ASENT NOMB_ASENT COD_POSTAL TELEFONO TELEFONO2 EXT_TEL1 EXT_TEL2 FAX CODIGO_ACT NOMBRE_ACT
      NOM_CENCOM NUM_LOCAL CORREOELEC WWW CORREOELE2 TIPOUNIECO TIPO_UE EST_PEROCU PER_OCU ESTATUS FECHA_ALTA LATITUD
      LONGITUD"),
    titulos = titulos("Llave DENUE|NIC|NOP|Clave entidad|Entidad federativa|Clave municipio|Municipio|Clave localidad|
      Localidad|\u00c1rea geoestad\u00edstica b\u00e1sica |Manzana|Nombre de la Unidad Econ\u00f3mica|Raz\u00f3n social|
      Tipo de vialidad|Nombre de la vialidad|Tipo entre vialidad 1|Nombre entre vialidad 1|Tipo entre vialidad 2|
      Nombre entre vialidad 2|Tipo vialidad posterior|Nombre vialidad posterior|N\u00famero exterior o kil\u00f3metro|
      Edificio, piso o nivel|N\u00famero o letra interior|Tipo de asentamiento humano|Nombre de asentamiento humano|
      C\u00f3digo postal|N\u00famero de tel\u00e9fono 1|Extensi\u00f3n 1|N\u00famero de tel\u00e9fono 2|Extensi\u00f3n 2|
      N\u00famero de fax|C\u00f3digo de la clase de actividad SCIAN|Nombre de clase de la actividad|
      Corredor industrial, centro comercial o mercado p\u00fablico|N\u00famero de local|Correo electr\u00f3nico 1|
      Sitio en Internet|Correo electr\u00f3nico 2|Tipo de establecimiento|Tipo de unidad econ\u00f3mica|
      Personal ocupado (estrato)|Descripcion estrato personal ocupado|Estatus de control de registros|
      Fecha de incorporaci\u00f3n al DENUE|Latitud|Longitud"),
    campos = separar("d_llave nic nop cve_ent entidad cve_mun municipio cve_loc localidad ageb manzana nom_estab
      nom_propie tipo_calle calle tipo_vial1 calle_1 tipo_vial2 calle_2 tipo_vial3 calle_3 numero_ext edificio
      numero_int tipo_asent colonia cod_postal telefono1 telefono2 ext_tel1 ext_tel2 fax clase_act desc_act centro_com
      num_local correoelec www correoele2 tipo_estab tipo_ue est_perocu des_perocu estatus alta latitud longitud")
  ),
  `2015` = list(
    columnas = sub("CVE_MZA", "MANZANA", sub("CVE_AGEB", "AGEB", setdiff(columnas, c("CLEE", "CVEGEO")))),
    titulos = titulos("ID|Nombre de la Unidad Econ\u00f3mica|Raz\u00f3n social|C\u00f3digo de la clase de actividad SCIAN|
      Nombre de clase de la actividad|Descripcion estrato personal ocupado|Tipo de vialidad|Nombre de la vialidad|
      Tipo de entre vialidad 1|Nombre de entre vialidad 1|Tipo de entre vialidad 2|Nombre de entre vialidad 2|
      Tipo de entre vialidad 3|Nombre de entre vialidad 3|N\u00famero exterior o kil\u00f3metro|Letra exterior|Edificio|
      Edificio piso|N\u00famero interior|Letra interior|Tipo de asentamiento humano|Nombre de asentamiento humano|
      Tipo centro comercial|Corredor industrial, centro comercial o mercado p\u00fablico|N\u00famero de local|C\u00f3digo Postal|
      Clave entidad|Entidad federativa|Clave municipio|Municipio|Clave localidad|Localidad|
      \u00c1rea geoestad\u00edstica b\u00e1sica |Manzana|N\u00famero de tel\u00e9fono|Correo electr\u00f3nico|Sitio en Internet|
      Tipo de establecimiento|Latitud|Longitud|Fecha de incorporaci\u00f3n al DENUE"),
    campos = separar("id nom_estab raz_social codigo_act nombre_act per_ocu tipo_vial nom_vial tipo_v_e_1 nom_v_e_1
      tipo_v_e_2 nom_v_e_2 tipo_v_e_3 nom_v_e_3 numero_ext letra_ext edificio edificio_e numero_int letra_int tipo_asent
      nomb_asent tipoCenCom nom_CenCom num_local cod_postal cve_ent entidad cve_mun municipio cve_loc localidad ageb
      manzana telefono correoelec www tipoUniEco latitud longitud fecha_alta")
  )
)
sin_2013 <- !formas$`2012`$columnas %in% c("NIC", "NOP", "TIPO_UE")
formas$`2013` <- list(
  columnas = formas$`2012`$columnas[sin_2013],
  titulos = formas$`2012`$titulos[sin_2013],
  campos = formas$`2012`$campos[sin_2013]
)
formas$`2013`$titulos[match(c("TELEFONO2", "EXT_TEL1"), formas$`2013`$columnas)] <- c(
  "N\u00famero de tel\u00e9fono 2", "Extensi\u00f3n 1"
)
for (forma in formas) {
  stopifnot(length(forma$columnas) == length(forma$titulos), length(forma$columnas) == length(forma$campos))
}

# Establecimientos con las columnas de una edicion anterior.
en_forma <- function(datos, forma) {
  datos$AGEB <- datos$CVE_AGEB
  datos$MANZANA <- datos$CVE_MZA
  datos$D_LLAVE <- 90000000 + datos$ID
  datos$NIC <- sprintf("%07d", datos$ID)
  datos$NOP <- "01"
  datos$TELEFONO2 <- ifelse(is.na(datos$TELEFONO), NA, sub("^55555501", "55555502", datos$TELEFONO))
  datos$EXT_TEL1 <- ifelse(is.na(datos$TELEFONO), NA, "123")
  datos$EXT_TEL2 <- NA_character_
  datos$FAX <- NA_character_
  datos$CORREOELE2 <- NA_character_
  datos$TIPO_UE <- "U"
  datos$EST_PEROCU <- as.character(match(datos$PER_OCU, estratos))
  datos$ESTATUS <- "1"
  datos[formas[[forma]]$columnas]
}

# Escritura ------------------------------------------------------------------------------

# Texto de un CSV. Con `comillas = FALSE` solo las llevan las celdas que las necesitan;
# `pegado` quita el salto de linea del encabezado.
texto_csv <- function(datos, nombres, comillas = TRUE, fin = "\r\n", pegado = FALSE) {
  citar <- function(texto) {
    con <- paste0("\"", gsub("\"", "\"\"", texto, fixed = TRUE), "\"")
    ifelse(comillas | grepl("[\",]", texto), con, texto)
  }
  celdas <- vapply(datos, function(valores) {
    texto <- if (is.numeric(valores)) format(valores, scientific = FALSE, trim = TRUE, digits = 15) else valores
    texto[is.na(valores)] <- ""
    citar(texto)
  }, character(nrow(datos)))
  dim(celdas) <- c(nrow(datos), length(datos))
  encabezado <- paste(citar(nombres), collapse = ",")
  filas <- paste(apply(celdas, 1, paste, collapse = ","), collapse = fin)
  paste0(encabezado, if (pegado) "" else fin, filas, fin)
}
# "\001" y "\002" son una letra que perdio la mitad: el primer byte de su UTF-8 y una
# interrogacion que abre o que cierra
bytes <- function(texto, codificacion = "CP1252", marca = FALSE) {
  datos <- if (codificacion == "UTF-8") {
    charToRaw(enc2utf8(texto))
  } else {
    iconv(enc2utf8(texto), from = "UTF-8", to = codificacion, toRaw = TRUE)[[1]]
  }
  perdidas <- list(as.raw(c(0xc3, 0xbf)), as.raw(c(0xc3, 0x3f)))
  datos <- as.list(datos)
  for (i in seq_along(perdidas)) {
    datos[vapply(datos, identical, NA, as.raw(i))] <- perdidas[i]
  }
  datos <- unlist(datos)
  if (marca) c(as.raw(c(0xef, 0xbb, 0xbf)), datos) else datos
}
leer_bytes <- function(ruta) readBin(ruta, "raw", n = file.size(ruta))
escribir <- function(ruta, datos) {
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  writeBin(datos, ruta)
}
comprimir <- function(carpeta, nombre) {
  anterior <- setwd(carpeta)
  on.exit(setwd(anterior))
  utils::zip(file.path(destino, nombre), list.files(".", recursive = TRUE), flags = "-r9Xq")
}

# Lo que acompaña a los datos: desde 2016, el diccionario y los metadatos; antes,
# un PDF (en 2015, nada). `edicion` es "2026/11".
acompanar <- function(carpeta, edicion) {
  year <- as.integer(substr(edicion, 1, 4))
  if (year >= 2016) {
    escribir(
      file.path(carpeta, "diccionario_de_datos", "denue_diccionario_de_datos.csv"),
      bytes("NOMBRE,TIPO,LONGITUD,DESCRIPCI\u00d3N\r\nid,num\u00e9rico,10,Identificador del establecimiento\r\n")
    )
    escribir(
      file.path(carpeta, "metadatos", "metadatos_denue.txt"),
      bytes(paste0(
        "Identifier: MEX-INEGI.EEC2.05\r\nTitle: Directorio Estad\u00edstico Nacional de Unidades Econ\u00f3micas (DENUE) ",
        substr(edicion, 6, 7), "_", substr(edicion, 1, 4), "\r\nModified: ", sub("/", "-", edicion),
        "-25\r\nPublisher: INEGI\r\n"
      ))
    )
  } else if (year < 2015) {
    escribir(file.path(carpeta, "diccionario_de_datos.pdf"), charToRaw("%PDF-1.4 muestra"))
  }
}

# Zip con un CSV. `clave` es "01" o "00_61"; `sufijo`, lo que sigue en el nombre.
zip_csv <- function(clave, sufijo, edicion, texto, ..., nombre = paste0("denue_", clave, sufijo, "_csv.zip")) {
  carpeta <- tempfile("muestra_")
  dir.create(carpeta)
  acompanar(carpeta, edicion)
  escribir(file.path(carpeta, "conjunto_de_datos", paste0("denue_inegi_", sub("^00_", "", clave), "_.csv")), bytes(texto, ...))
  comprimir(carpeta, nombre)
}

# Declaraciones de las coordenadas, como las escribe el INEGI.
proyecciones <- c(
  lambert_2010 = paste0(
    'PROJCS["Lambert_Conformal_Conic_Mexico",GEOGCS["GCS_ITRF_1992",DATUM["D_ITRF_1992",SPHEROID["GRS_1980",6378137.0,',
    '298.257222101]],PRIMEM["Greenwich",0.0],UNIT["Degree",0.0174532925199433]],PROJECTION["Lambert_Conformal_Conic"],',
    'PARAMETER["False_Easting",2500000.0],PARAMETER["False_Northing",0.0],PARAMETER["Central_Meridian",-102.0],',
    'PARAMETER["Standard_Parallel_1",17.5],PARAMETER["Standard_Parallel_2",29.5],PARAMETER["Scale_Factor",1.0],',
    'PARAMETER["Latitude_Of_Origin",12.0],UNIT["Meter",1.0]]'
  ),
  lambert_2011 = paste0(
    'PROJCS["ITRF_1992Lambert_Conformal_Conic",GEOGCS["GCS_ITRF_1992",Datum["D_ITRF_1992",SPHEROID["GRS_1980",6378137,',
    '298.257222101]],PRIMEM["Greenwich",0],UNIT["Degree",0.0174532925199433]],PROJECTION["Lambert_Conformal_Conic"],',
    'PARAMETER["False_Easting",2500000],PARAMETER["False_Northing",0],PARAMETER["Central_Meridian",-102],',
    'PARAMETER["Standard_Parallel_1",17.5],PARAMETER["Standard_Parallel_2",29.5],PARAMETER["Latitude_Of_Origin",12],',
    'UNIT["Meter",1]]\r\n'
  ),
  wgs84_dd = paste0(
    'GEOGCS["WGS84(DD)", DATUM["WGS84", SPHEROID["WGS84", 6378137.0, 298.257223563]], PRIMEM["Greenwich", 0.0], ',
    'UNIT["degree", 0.017453292519943295], AXIS["Geodetic longitude", EAST], AXIS["Geodetic latitude", NORTH]]'
  ),
  wgs84_gcs = paste0(
    'GEOGCS["GCS_WGS_1984",DATUM["D_WGS_1984",SPHEROID["WGS_1984",6378137,298.257223563]],PRIMEM["Greenwich",0],',
    'UNIT["Degree",0.017453292519943295]]'
  )
)

# Agrega una capa a `carpeta`, sin declarar la codificacion del texto. Los puntos
# salen de `puntos` (longitud y latitud), que en los SHP dañados no son los de sus
# columnas. `cortados` son los nombres de los campos cuando no los puede escribir sf.
agregar_capa <- function(carpeta, nombre, datos, campos, proyeccion, codificacion = "CP1252",
                         puntos = datos[c("LONGITUD", "LATITUD")], cortados = NULL) {
  geometria <- sf::st_geometry(sf::st_as_sf(puntos, coords = 1:2, crs = 4326))
  if (startsWith(proyeccion, "lambert")) {
    geometria <- sf::st_transform(geometria, 6362)
  }
  names(datos) <- campos
  dir.create(file.path(carpeta, "conjunto_de_datos"), showWarnings = FALSE)
  base <- file.path(carpeta, "conjunto_de_datos", nombre)
  capa <- suppressWarnings(sf::st_set_crs(sf::st_set_geometry(datos, geometria), NA))
  suppressMessages(suppressWarnings(
    sf::st_write(capa, paste0(base, ".shp"), quiet = TRUE, layer_options = paste0("ENCODING=", codificacion))
  ))
  # sf abrevia los nombres si alguno tiene mas de diez letras: aqui no debe pasar
  escritos <- names(foreign::read.dbf(paste0(base, ".dbf"), as.is = TRUE))
  stopifnot(identical(escritos, campos))
  unlink(paste0(base, c(".prj", ".cpg")))
  escribir(paste0(base, ".prj"), charToRaw(proyecciones[[proyeccion]]))
  # Byte 29 del encabezado del DBF: ninguna pagina de codigos
  dbf <- leer_bytes(paste0(base, ".dbf"))
  dbf[30] <- as.raw(0)
  # Cada campo ocupa 32 bytes despues de los primeros 32; los once primeros son su nombre
  for (i in seq_along(cortados)) {
    dbf[32 * i + 1:11] <- c(cortados[[i]], raw(11 - length(cortados[[i]])))
  }
  writeBin(dbf, paste0(base, ".dbf"))
  invisible(base)
}
zip_shp <- function(clave, sufijo, edicion, datos, campos, proyeccion, ...) {
  carpeta <- tempfile("muestra_")
  dir.create(carpeta)
  acompanar(carpeta, edicion)
  agregar_capa(carpeta, paste0("denue_inegi_", sub("^00_", "", clave), "_"), datos, campos, proyeccion, ...)
  comprimir(carpeta, paste0("denue_", clave, sufijo, "_shp.zip"))
}

# Ediciones de 2010 a 2013 -----------------------------------------------------------------

# En 2010 y 2011, el estrato va en mayusculas
de_2010 <- function(clave, forma, n = 4) {
  datos <- en_forma(establecimientos(clave, n), forma)
  datos$PER_OCU <- toupper(datos$PER_OCU)
  datos$TIPOUNIECO <- toupper(datos$TIPOUNIECO)
  if ("FECHA_ALTA" %in% names(datos)) {
    datos$FECHA_ALTA <- "JULIO 2010"
  }
  datos
}
con_oid <- function(datos) cbind(datos, OID = seq_len(nrow(datos)))
f <- formas$`2010`
ags <- de_2010("01", "2010")
zac <- de_2010("32", "2010", 3)
zip_csv("01", "_2010", "2010", texto_csv(ags, f$titulos))
zip_csv("32", "_2011", "2010", texto_csv(zac, f$titulos))
zip_shp("01", "_2010", "2010", con_oid(ags), c(f$campos, "OID"), "lambert_2010")

# En seis entidades, el nombre de la capa tiene acentos en la pagina de codigos de DOS,
# sin la marca que los declararia como UTF-8: se escribe otra letra y se cambia despues
carpeta <- tempfile("muestra_")
dir.create(carpeta)
agregar_capa(carpeta, "DENUE M#xico", con_oid(de_2010("15", "2010", 3)), c(f$campos, "OID"), "lambert_2010")
comprimir(carpeta, "denue_15_2010_shp.zip")
zip <- leer_bytes(file.path(destino, "denue_15_2010_shp.zip"))
hallados <- grepRaw("DENUE M#xico", zip, fixed = TRUE, all = TRUE)
stopifnot(length(hallados) == 8)
zip[hallados + 7] <- as.raw(0x82)
writeBin(zip, file.path(destino, "denue_15_2010_shp.zip"))
zip_shp("32", "_2011", "2010", con_oid(zac), c(f$campos, "OID"), "lambert_2010")

f <- formas$`2011`
col <- de_2010("06", "2011")
zip_csv("06", "_2011", "2011", texto_csv(col, f$titulos))
zip_shp("06", "_2011", "2011", con_oid(col), c(f$campos, "OID"), "lambert_2011", codificacion = "UTF-8")

# En 2012, el nombre de la actividad trae los del sector, el subsector, la rama y la
# subrama, rellenos con espacios; en el SHP, cortado a 100 letras, solo el del sector
de_2012 <- function(clave, forma = "2012", n = 4) {
  datos <- en_forma(establecimientos(clave, n), forma)
  datos$TIPOUNIECO <- ifelse(datos$TIPOUNIECO == "Fijo", "1", "2")
  datos$FECHA_ALTA <- "JULIO 2010"
  niveles <- list("SECTOR DE MUESTRA", "-Subsector", "-Rama", paste0("-", datos$NOMBRE_ACT))
  datos$NOMBRE_ACT <- do.call(paste0, lapply(niveles, formatC, width = -150))
  datos
}
f <- formas$`2012`
for (clave in c("06", "07")) {
  zip_csv(clave, "_2012", "2012", texto_csv(de_2012(clave), f$titulos))
}
col <- de_2012("06")
col$NOMBRE_ACT <- "SECTOR DE MUESTRA"
zip_shp("06", "_2012", "2012", col, f$campos, "wgs84_dd")

# Coahuila y la Ciudad de Mexico: los campos del SHP son los titulos del CSV cortados a
# diez bytes, y uno queda a la mitad de una letra con acento ("Extensi#_1"). Las claves
# son numeros
coa <- de_2012("05")
coa$NOMBRE_ACT <- trimws(substr(coa$NOMBRE_ACT, 1, 254))
claves <- c("CVE_ENT", "CVE_MUN", "CVE_LOC", "MANZANA", "COD_POSTAL", "CODIGO_ACT", "TIPOUNIECO", "EST_PEROCU", "ESTATUS")
coa[claves] <- lapply(coa[claves], as.integer)
cortados <- lapply(titulos("Llave DENU|NIC|NOP|Clave enti|Entidad fe|Clave muni|Municipio|Clave loca|Localidad|
  \u00c1rea geoe|Manzana|Nombre de|Raz\u00f3n soc|Tipo de vi|Nombre d_1|Tipo entre|Nombre ent|Tipo ent_1|Nombre e_1|
  Tipo viali|Nombre via|N\u00famero ex|Edificio,|N\u00famero o|Tipo de as|Nombre d_2|C\u00f3digo Po|N\u00famero de|
  Extensi\u00f3n|N\u00famero _1|Extensi#_1|N\u00famero _2|C\u00f3digo de|Nombre d_3|Corredor i|N\u00famero _3|
  Correo ele|Sitio en I|Correo e_1|Tipo de es|Tipo de un|Personal o|Descripcio|Estatus de|Fecha de i|Latitud|
  Longitud"), function(titulo) {
  letras <- charToRaw(enc2utf8(titulo))
  letras[letras == charToRaw("#")] <- as.raw(0xc3)
  letras
})
stopifnot(length(cortados) == length(f$campos), lengths(cortados) <= 10)
zip_shp("05", "_2012", "2012", coa, f$campos, "wgs84_gcs", codificacion = "UTF-8", cortados = cortados)

# Guerrero y Jalisco: titulos en el orden de los datos, claves sin ceros y la longitud
# antes que la latitud
sin_ceros <- function(datos) {
  for (columna in intersect(names(datos), c("CVE_ENT", "CVE_MUN", "CVE_LOC", "AGEB", "MANZANA", "cve_ent"))) {
    datos[[columna]] <- sub("^0+(?=.)", "", datos[[columna]], perl = TRUE)
  }
  datos
}
bien <- f$titulos
bien[match(c("TELEFONO2", "EXT_TEL1", "NOMBRE_ACT", "PER_OCU"), f$columnas)] <- c(
  "N\u00famero de tel\u00e9fono 2", "Extensi\u00f3n 1", "Nombre de clase dela actividad", "Descripci\u00f3n de estrato de personal ocupado"
)
primeras <- setdiff(f$columnas, c("LATITUD", "LONGITUD"))
orden <- match(c(primeras, "LONGITUD", "LATITUD"), f$columnas)

# En Jalisco, los titulos de la latitud y la longitud estan cambiados
jal <- sin_ceros(de_2012("14"))
jal$NOMBRE_ACT <- "SECTOR DE MUESTRA"
jal$FECHA_ALTA <- "jul-10"
zip_csv("14", "_2012", "2012", texto_csv(jal[c(primeras, "LATITUD", "LONGITUD")], bien[orden], comillas = FALSE))

# En Guerrero faltan los nombres de las areas, de la actividad y del estrato
gro <- sin_ceros(de_2012("12"))
gro[c("ENTIDAD", "MUNICIPIO", "LOCALIDAD", "NOMBRE_ACT", "PER_OCU")] <- NA_character_
campos <- sub("^correoele2$", "correoel_1", f$campos)
zip_shp("12", "_2012", "2012", gro[orden], campos[orden], "wgs84_gcs")
gro$FECHA_ALTA <- "jul-10"
zip_csv("12", "_2012", "2012", texto_csv(gro[orden], bien[orden], comillas = FALSE))

f <- formas$`2013`
col <- de_2012("06", "2013")
col$NOMBRE_ACT <- establecimientos("06", 4)$NOMBRE_ACT
zip_csv("06", "_2013", "2013/10", texto_csv(col, f$titulos))
zip_shp("06", "_2013", "2013/10", col, f$campos, "wgs84_gcs")

# Ediciones de 2015 a 2024 -----------------------------------------------------------------

f <- formas$`2015`
ags <- en_forma(establecimientos("01", 8), "2015")
ags$FECHA_ALTA <- "DICIEMBRE 2014"
zip_csv("01", "_25022015", "2015", texto_csv(ags, f$titulos, fin = "\n"), codificacion = "UTF-8", marca = TRUE)
gto <- en_forma(establecimientos("11", 4), "2015")
zip_csv("11", "_25022015", "2015", texto_csv(gto, f$campos))

# El SHP corta el estrato a 15 bytes ("251 y mas pers", con el acento) y el tipo de
# centro comercial a 30, a la mitad de una letra con acento en UTF-8
corta <- ags
corta$PER_OCU <- vapply(corta$PER_OCU, function(x) {
  texto <- rawToChar(utils::head(charToRaw(enc2utf8(x)), 15))
  Encoding(texto) <- "UTF-8"
  texto
}, character(1), USE.NAMES = FALSE)
corta$TIPOCENCOM <- ifelse(is.na(corta$TIPOCENCOM), NA, "MERCADO P#")
carpeta <- tempfile("muestra_")
dir.create(carpeta)
base <- agregar_capa(carpeta, "denue_inegi_01_", corta, f$campos, "wgs84_dd", codificacion = "UTF-8")
dbf <- leer_bytes(paste0(base, ".dbf"))
dbf[dbf == charToRaw("#")] <- as.raw(0xc3)
writeBin(dbf, paste0(base, ".dbf"))
comprimir(carpeta, "denue_01_25022015_shp.zip")

# Enero de 2016: encabezado pegado a la primera fila
tele <- do.call(rbind, lapply(c("01", "06", "14"), function(clave) {
  datos <- en_forma(establecimientos(clave, 8), "2015")
  datos[datos$CODIGO_ACT == "517311", ]
}))
zip_csv(
  "00_51", "_0116", "2016/01", texto_csv(tele, f$campos, fin = "\n", pegado = TRUE), codificacion = "UTF-8", marca = TRUE
)

# Noviembre de 2017: dos versiones de la capa, la segunda con otro nombre
mich <- en_forma(establecimientos("16", 4), "2015")
carpeta <- tempfile("muestra_")
dir.create(carpeta)
acompanar(carpeta, "2017/11")
agregar_capa(carpeta, "denue_inegi_16_", mich, f$campos, "wgs84_gcs", codificacion = "UTF-8")
agregar_capa(carpeta, "DENUE_16_anterior", mich[1:2, ], f$campos, "wgs84_gcs", codificacion = "UTF-8")
comprimir(carpeta, "denue_16_1117_shp.zip")

# Marzo de 2018: en doce SHP, el UTF-8 del texto se tomo por Windows y se volvio a guardar
# en UTF-8. La "A" y la "I" mayusculas con acento perdieron su segundo byte, que no esta
# definido en Windows
mor <- en_forma(establecimientos("17", 5), "2015")
mor$NOM_ESTAB <- c(
  "PAPELER\u00cdA EJEMPLO", "JARD\u00cdN DE NI\u00d1OS EJEMPLO", "MEC\u00c1NICO AUTOMOTR\u00cdZ PRUEBA", "Caf\u00e9 \u00c1ngel de la Muestra",
  "\u00cd\u00d1IGO, PELUQUER\u00cdA INVENTADA"
)
mor$NOM_VIAL <- c("BENITO JU\u00c1REZ", "MANUEL G\u00d3MEZ MOR\u00cdN", "JOS\u00c9 MAR\u00cdA MOR\u00c1N", "L\u00c1ZARO C\u00c1RDENAS", "\u00c1LVARO OBREG\u00d3N")
zip_csv("17", "_0318", "2018/03", texto_csv(mor, f$campos))
codificar_dos_veces <- function(x) {
  vapply(x, function(texto) {
    if (is.na(texto)) {
      return(NA_character_)
    }
    leidos <- vapply(charToRaw(enc2utf8(texto)), function(byte) {
      letra <- iconv(rawToChar(byte), from = "CP1252", to = "UTF-8")
      if (is.na(letra)) "\ufffd" else letra
    }, "")
    paste(leidos, collapse = "")
  }, "", USE.NAMES = FALSE)
}
textos <- vapply(mor, is.character, NA)
mor[textos] <- lapply(mor[textos], codificar_dos_veces)
stopifnot(identical(mor$NOM_VIAL[1], "BENITO JU\u00c3\ufffdREZ"))
zip_shp("17", "_0318", "2018/03", mor, f$campos, "wgs84_gcs", codificacion = "UTF-8")

# Noviembre de 2019: claves sin ceros, y un SHP con la latitud y la longitud dañadas
zip_csv("01", "_1119", "2019/11", texto_csv(sin_ceros(en_forma(establecimientos("01", 8), "2015")), f$campos))
danado <- en_forma(establecimientos("11", 4), "2015")
danado$LATITUD <- 9.99999999
danado$LONGITUD <- -0.99999999
zip_shp(
  "11", "_1119", "2019/11", con_oid(danado), c(f$campos, "oid"), "wgs84_gcs",
  puntos = establecimientos("11", 4)[c("LONGITUD", "LATITUD")]
)

# Mayo de 2024: 42 columnas. La tabla esta en Windows, con algunos textos en UTF-8 que
# perdieron la mitad de una letra ("LOPEZ", "ESPANA", "RIO")
con_clee <- function(datos) {
  names(datos)[match(c("CVE_AGEB", "CVE_MZA"), names(datos))] <- c("AGEB", "MANZANA")
  datos[setdiff(names(datos), "CVEGEO")]
}
jal <- con_clee(establecimientos("14", 6))
jal$NOM_VIAL <- c("L\001PEZ MATEOS", "PASEO DE ESPA\001A", "R\002O DE LA MUESTRA", "H\u00c9ROE DE PRUEBA", "CA\001\001N", "BENITO JU\002REZ")
cortos <- append(f$campos, "clee", after = 1)
zip_csv("14", "_0524", "2024/05", texto_csv(jal, cortos))

# Edicion mas reciente, noviembre de 2026 -----------------------------------------------------

# La localidad va rellena con espacios
rellena <- function(datos) {
  datos$LOCALIDAD <- formatC(datos$LOCALIDAD, width = -110)
  datos
}
partes <- list(
  "01" = establecimientos("01", 8), "02" = establecimientos("02", 4), "06" = establecimientos("06", 6),
  "14" = establecimientos("14", 8), "15_1" = establecimientos("15", 5), "15_2" = establecimientos("15", 4, desde = 5)
)
for (clave in names(partes)) {
  zip_csv(clave, "", "2026/11", texto_csv(rellena(partes[[clave]]), columnas))
}
educacion <- do.call(rbind, unname(partes))
educacion <- educacion[startsWith(educacion$CODIGO_ACT, "61"), ]
zip_csv("00_61", "", "2026/11", texto_csv(rellena(educacion), columnas))

zip_shp("01", "", "2026/11", partes[["01"]], columnas, "wgs84_gcs")
zip_shp("06", "", "2026/11", partes[["06"]], columnas, "wgs84_dd")
zip_shp("00_61", "", "2026/11", educacion, columnas, "wgs84_gcs")
zip_shp(
  "02", "", "2026/11", partes[["02"]], columnas, "wgs84_gcs",
  puntos = data.frame(LONGITUD = rep(-124.446, 4), LATITUD = 10.258)
)

# La edicion que el INEGI pondra despues en la misma direccion
zip_csv(
  "01", "", "2027/05", texto_csv(rellena(establecimientos("01", 9)), columnas),
  nombre = "siguiente_01_csv.zip"
)

# Zip que no dicen su edicion en el titulo de sus metadatos
zip_metadatos <- function(nombre, lineas) {
  carpeta <- tempfile("muestra_")
  escribir(file.path(carpeta, "metadatos", "metadatos_denue.txt"), bytes(paste0(paste(lineas, collapse = "\r\n"), "\r\n")))
  comprimir(carpeta, nombre)
}
zip_metadatos("metadatos_modificado.zip", c("Title: Directorio (DENUE) 11_2018", "Modified: 2026-11-25"))
zip_metadatos("metadatos_publicado.zip", c("Title: Directorio (DENUE)", "Issued: 2026-11-25"))

# Listado del servicio de descargas del INEGI -----------------------------------------------------

# Respuestas del servicio para el directorio (tipo de documento 6): los archivos por
# actividad (area 0) y los de una entidad ("EE" es su clave). Son registros reales,
# leidos el 25 de diciembre de 2026.
registro <- function(id, titulo, csv, shp, ruta, anio, area, estandar = "CON_ESTANDAR") {
  sprintf(
    paste0(
      '{"consecutivo":"1","idArchivo":"%s","titulo":"%s","descripcion":"",',
      '"formato":"_csv.zip&%s&%s|_shp.zip&%s&%s|","tipoInformacion":"","areaGeografica":"","url":"",',
      '"extension":"csv|shp|","pathLogico":"%s","anioInformacion":"|%s","fechaActualizacion":null,',
      '"idAreaGeografica":"%s"}'
    ),
    id, titulo, csv, estandar, shp, estandar, ruta, anio, area
  )
}
profesionales <- "|Actividad econ\u00f3mica|Servicios profesionales, cient\u00edficos y t\u00e9cnicos"
escribir(file.path(destino, "api_directorio_0.json"), bytes(paste0("[", paste(c(
  paste0(
    '{"consecutivo":"510","idArchivo":"409","titulo":"|Diccionario de datos","descripcion":"",',
    '"formato":".pdf&219 KB&SIN_ESTANDAR|","tipoInformacion":"","areaGeografica":"","url":"","extension":"pdf|",',
    '"pathLogico":"/masiva/denue/denue_diccionario_de_datos","anioInformacion":"|2016","fechaActualizacion":null,',
    '"idAreaGeografica":"0"}'
  ),
  registro("397", paste(profesionales, "(2015)"), "7.72 MB", "20.1 MB", "/masiva/denue/2015/denue_54_25022015", "2015", 0, "SIN_ESTANDAR"),
  registro("4182883", profesionales, "11.5 MB", "22.7 MB", "/masiva/denue/denue_00_54", "11/2026", 0)
), collapse = ","), "]"), "UTF-8"))
escribir(file.path(destino, "api_directorio_EE.json"), bytes(paste0("[", paste(c(
  registro("359", "|2015", "4.15 MB", "11.0 MB", "/masiva/denue/2015/denue_EE_25022015", "2015", "EE", "SIN_ESTANDAR"),
  registro("3615697", "|2026/05", "6.48 MB", "13.3 MB", "/masiva/denue/2026_05/denue_EE_0526", "05/2026", "EE"),
  registro("4182885", "|2026/11", "6.90 MB", "13.7 MB", "/masiva/denue/denue_EE", "11/2026", "EE")
), collapse = ","), "]"), "UTF-8"))

message(length(list.files(destino)), " archivos en ", destino)
print(file.info(list.files(destino, full.names = TRUE))["size"])
