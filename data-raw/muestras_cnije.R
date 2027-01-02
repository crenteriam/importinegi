# Genera los archivos de muestra con los que se prueba cnije() sin conexion
# (tests/testthat/fixtures/cnije).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cnije.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional de
# Impartición de Justicia Estatal (CNIJE), que se revisó el 29 de diciembre de 2026 en los
# 1,255 zip del INEGI. Los nombres de los archivos, de las tablas y de las columnas son los
# del INEGI. Algunas tablas del censo traen nombres de personas servidoras públicas: aquí no
# hay ninguno. Cada muestra reproduce una de las formas que la función debe leer:
#
#   cnije2025_personal          Edición 2025: la entidad se llama cvegeo, con índice y
#                               diccionario en forma de tabla.
#   cnije2024_delitos           Edición 2024: una fila por municipio y una columna por delito.
#   cnije2021_delitos           Edición 2021: una lista de municipios partida en dos tablas
#                               (m2s8p1 y m2s8p1_a), por delito.
#   cnije2020_materiales        Edición 2020: claves de dos cifras con su total y su
#                               desglose, que solo el catálogo distingue.
#   cnije2019_delitos           Edición 2019: una lista partida en la que "No identificado"
#                               trae cantidades en las dos partes y un municipio se repite.
#   cnije2019_actos             Edición 2019: un total con una sola parte y una fila con el
#                               total de todas.
#   cnije2019_sentenciados      Edición 2019: a una descripción del diccionario le falta el
#                               paréntesis que la abre.
#   cnije2018_tocas             Edición 2018: un diccionario que no se puede leer.
#   cnije2017_presupuesto       Edición 2017: preorjur y presuorg, con el contenido cambiado.
#   cnije2016_causas            Edición 2016: las filas de una pregunta de caup_pen están dos
#                               veces en tres entidades.
#   cnije2015_alternativa       Edición 2015: los archivos terminan en "_ije2015", y un
#                               catálogo viene vacío; el correcto está en los microdatos
#                               (_dbf).
#   cnije2014_alternativa       Edición 2014: el zip que el INEGI lista como CSV trae DBF, y
#   cnije2014_presupuesto       el que lista como DBF, los CSV de otro tema.
#   cnije2012_jurisdiccionales  Edición 2012: rec_horg perdió sus claves, y rec_porg y un
#                               catálogo no están; los correctos, en los microdatos (_dbf).
#   cnije2012_consejo           Edición 2012: dos nombres de columna intercambiados.
#   cnije2012_ingresos          Edición 2012: una tabla con tres columnas que dicen a qué
#                               pregunta pertenece cada fila.
#   cnije2011_funciones         Edición 2011: ubic_geo es la clave de la entidad, y once
#                               columnas llevan el nombre de otra.
#
# Las entradas con "\" se guardan así solo si el script corre en Linux o
# macOS: en Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cnije")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Líneas de un CSV a partir de una tabla, para escribir_zip_crudo()
lineas_csv <- function(datos) {
  utils::capture.output(utils::write.csv(datos, row.names = FALSE, na = ""))
}
entrada <- function(nombre, contenido) {
  list(
    nombre = if (is.raw(nombre)) nombre else charToRaw(nombre),
    contenido = if (is.data.frame(contenido)) lineas_csv(contenido) else contenido
  )
}
# Entradas de un tema. `raiz` es la carpeta en la que vienen todas las demás hasta 2012;
# `siglas`, el final del nombre de cada archivo, desde 2018, y `diccionario`, las líneas del
# diccionario de las ediciones anteriores a 2020, que es un documento
entradas <- function(datos, catalogos, raiz = "", siglas = "", diccionario = NULL, separador = "/") {
  con_raiz <- function(texto) if (is.raw(raiz)) c(raiz, charToRaw(texto)) else paste0(raiz, texto)
  archivos <- function(carpeta, tablas) {
    lapply(names(tablas), function(nombre) {
      entrada(con_raiz(paste0(carpeta, separador, nombre, siglas, ".csv")), tablas[[nombre]])
    })
  }
  c(
    list(entrada(con_raiz(paste0("metadatos", separador)), raw())),
    archivos("catalogos", catalogos),
    archivos("conjunto_de_datos", datos),
    if (!is.null(diccionario)) {
      list(entrada(con_raiz(paste0("diccionario_de_datos", separador, "diccionario_datos_tema", siglas, ".csv")), diccionario))
    },
    list(entrada(con_raiz(paste0("metadatos", separador, "metadatos_cnije.txt")), "Muestra inventada"))
  )
}
# Las del diccionario de las ediciones desde 2020, una tabla por cada tabla de datos. En
# `textos`, la descripción de las columnas que la necesitan
diccionarios <- function(columnas, year, textos = character()) {
  lapply(names(columnas), function(nombre) {
    propias <- columnas[[nombre]]
    entrada(paste0("diccionario_de_datos/diccionario_de_datos_", nombre, "_cnije", year, ".csv"), tabla(
      COLUMNA = propias, DESCRIPCION = ifelse(propias %in% names(textos), textos[propias], paste("Variable", propias)),
      ORIGEN = "SECC I", TIPO_DATO = "Num\u00e9rico", LONGITUD = "15", CODIGO_VALIDO = "0-999999999999999, NA, NSS"
    ))
  })
}
indice <- function(...) {
  textos <- c(...)
  tabla(ARCHIVO = names(textos), CONTENIDO = unname(textos))
}
# Un renglón del diccionario de las ediciones anteriores a 2020
describe <- function(nombre, texto, abre = " (") {
  paste0("\"Archivo: ", toupper(nombre), ".dbf", abre, texto, ")\",,,,")
}

# Cuatro entidades: su clave sin ceros a la izquierda, con ellos y su nombre
clave <- c("1", "9", "14", "31")
clave2 <- c("01", "09", "14", "31")
nombre <- c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Yucat\u00e1n")
entidad <- tabla(entidad = clave2, descrip = nombre)
entidad_a <- tabla(entidad_a = clave, descrip = nombre)

# Edición 2025: recursos humanos ---------------------------------------------------------
# Las 32 entidades traen su clave dos veces. El personal de las magistraturas y juzgados va
# en la primera categoría
organos <- tabla(
  cvegeo = rep(clave2, each = 2), cve_ent = rep(clave2, each = 2), organos_r = rep(c("1", "2"), 4),
  sexostt = c("520", "210", "4100", "1900", "2300", "NSS", "640", "300"), sexos1 = c("220", "100", "1700", "900", "1000", "NSS", "280", "140"),
  sexos2 = c("300", "110", "2400", "1000", "1300", "NSS", "360", "160"), sexosne = "0"
)
cargos <- tabla(
  cvegeo = rep(clave2, each = 2), cve_ent = rep(clave2, each = 2), carfunde_f = rep(c("1", "2"), 4),
  sexostt = c("40", "480", "350", "3750", "180", "2120", "60", "580"), sexos1 = c("22", "198", "170", "1530", "100", "900", "32", "248"),
  sexos2 = c("18", "282", "180", "2220", "80", "1220", "28", "332")
)
escribir_zip_crudo("cnije2025_personal.zip", c(
  entradas(
    datos = list(
      "0_indice" = indice(
        m1s3p1 = "Personal adscrito al Poder Judicial, seg\u00fan tipo de \u00f3rgano y sexo, al cierre del a\u00f1o 2024.",
        m1s3p2 = "Personal adscrito a los \u00f3rganos jurisdiccionales del Poder Judicial, seg\u00fan cargo y/o funci\u00f3n y sexo, al cierre del a\u00f1o 2024."
      ),
      m1s3p1 = organos, m1s3p2 = cargos
    ),
    catalogos = list(
      cve_ent = tabla(cvegeo = clave2, cve_ent = clave2, nom_ent = nombre),
      organos_r = tabla(organos_r = c("1", "2"), descrip = c("\u00d3rganos jurisdiccionales", "\u00d3rganos administrativos y/o unidades administrativas")),
      carfunde_f = tabla(carfunde_f = c("0", "1", "2"), descrip = c("No aplica", "Personas magistradas y juzgadoras", "Dem\u00e1s personal"))
    ),
    siglas = "_cnije2025"
  ),
  diccionarios(list(m1s3p1 = names(organos), m1s3p2 = names(cargos)), 2025)
))

# Edición 2024: un delito por columna ----------------------------------------------------
# delit12 (secuestro) es la suma de delit13 a delit18, y delit10, un delito sin desglose
por_municipio <- tabla(
  entidad_a = c("1", "1", "14"), enticve1 = c("1", "1", "14"), numeral = c("1", "2", "1"), municve1 = c("1", "997", "39"),
  municip1 = c("Aguascalientes", "No especificado", "Guadalajara"), delit10 = c("30", "0", "210"), delit12 = c("4", "0", "9"),
  delit13 = c("1", "0", "3"), delit14 = c("0", "0", "2"), delit15 = c("2", "0", "0"), delit16 = c("0", "0", "4"), delit17 = c("0", "0", "0"),
  delit18 = c("1", "0", "0"), delit20 = c("7", "1", "NSS")
)
escribir_zip_crudo("cnije2024_delitos.zip", c(
  entradas(
    datos = list(
      "0_indice" = indice(
        m2pcp = "Delitos registrados en las causas penales ingresadas, seg\u00fan municipio o demarcaci\u00f3n territorial de ocurrencia y tipo de delito, durante el a\u00f1o 2023."
      ),
      m2pcp = por_municipio
    ),
    catalogos = list(entidad_a = entidad_a),
    siglas = "_cnije2024"
  ),
  diccionarios(
    list(m2pcp = names(por_municipio)), 2024,
    c(delit10 = "Robo", delit12 = "Secuestro", delit13 = "Secuestro extorsivo", delit18 = "Secuestro: no identificado")
  )
))

# Edición 2021: delitos por municipio, en dos tablas ---------------------------------------
# Aguascalientes solo está en la primera. En Coahuila, la fila "Resto" (5998) es la suma de los
# dos municipios de la segunda tabla, que trae las columnas en otro orden. 20600 es la suma de
# 20601, 20602 y 20699
delitos <- c("10100", "20600", "20601", "20602", "20699", "99999")
por_delito <- function(entidad, municipio, valores) {
  tabla(entidad_a = entidad, tipdelit_d = delitos, ubicageo_c = municipio, totalca1 = as.character(valores))
}
m2s8p1 <- rbind(
  por_delito("1", "1001", c(12, 6, 3, 2, 1, 40)), por_delito("1", "1997", rep(0, 6)),
  por_delito("5", "5002", c(7, 1, 0, 0, 1, 3)), por_delito("5", "5998", c(9, 5, 2, 3, 0, 11)), por_delito("5", "5999", c(0, 0, 0, 0, 0, 2)),
  por_delito("20", "20067", rep("NSS", 6))
)
m2s8p1_a <- rbind(
  por_delito("5", "5001", c(4, 5, 2, 3, 0, 10)), por_delito("5", "5003", c(5, 0, 0, 0, 0, 1)), por_delito("5", "5998", rep("", 6))
)[c("entidad_a", "ubicageo_c", "tipdelit_d", "totalca1")]
texto <- paste(
  "registrados en las causas penales ingresadas a los \u00f3rganos jurisdiccionales de primera instancia, seg\u00fan tipo y",
  "municipio o demarcaci\u00f3n territorial de ocurrencia, durante el a\u00f1o 2020."
)
escribir_zip_crudo("cnije2021_delitos.zip", c(
  entradas(
    datos = list(
      "0_indice" = indice(m2s8p1 = paste("Delitos", texto), m2s8p1_a = paste("Delitos (complemento)", texto)),
      m2s8p1 = m2s8p1, m2s8p1_a = m2s8p1_a
    ),
    catalogos = list(
      entidad_a = tabla(entidad_a = c("1", "5", "20"), descrip = c("Aguascalientes", "Coahuila de Zaragoza", "Oaxaca")),
      tipdelit_d = tabla(
        tipdelit_d = delitos,
        descrip = c("Homicidio", "Secuestro", "Secuestro extorsivo", "Secuestro expr\u00e9s", "No especificado", "No especificado")
      ),
      ubicageo_c = tabla(
        ubicageo_c = c("1001", "5001", "5998"), entidad = c("01", "05", "05"), descenti = c("Aguascalientes", "Coahuila de Zaragoza", "Coahuila de Zaragoza"),
        municipi = c("01001", "05001", "05998"), descmpio = c("Aguascalientes", "Abasolo", "Resto de los municipios")
      )
    ),
    siglas = "_cnije2021"
  ),
  diccionarios(list(m2s8p1 = names(m2s8p1), m2s8p1_a = names(m2s8p1_a)), 2021)
))

# Edición 2020: recursos materiales ----------------------------------------------------------
# 10 es la suma de 11, 12 y 19. En m1p38, 11 y 12 son categorías como las demás
organismos <- function(...) {
  tabla(entidad_a = rep(c("1", "14"), each = 6), organism_a = rep(c("10", "11", "12", "19", "20", "99"), 2), ...)
}
escribir_zip_crudo("cnije2020_materiales.zip", entradas(
  datos = list(
    "0_indice" = indice(
      m1p38 = "Bienes inmuebles con los que contaba el Poder Judicial, seg\u00fan tipo, al cierre del a\u00f1o 2019.",
      m1p45 = "Aparatos y l\u00edneas telef\u00f3nicas en funcionamiento, seg\u00fan tipo de \u00f3rgano, al cierre del a\u00f1o 2019.",
      m1p47 = "Equipos inform\u00e1ticos en funcionamiento, seg\u00fan tipo de \u00f3rgano, al cierre del a\u00f1o 2019."
    ),
    m1p38 = tabla(entidad_a = rep(c("1", "14"), each = 4), bieninmu_a = rep(c("10", "11", "12", "99"), 2), juadmitt = c("20", "12", "8", "0", "90", "60", "30", "0")),
    m1p45 = organismos(apalin1 = c("110", "90", "20", "0", "60", "0", "300", "220", "80", "0", "150", "0")),
    m1p47 = organismos(
      eqinfo1 = c("500", "400", "90", "10", "210", "0", "1500", "1200", "300", "0", "700", "0"),
      eqinfo2 = c("480", "390", "80", "10", "200", "0", "1400", "NSS", "NSS", "0", "650", "0")
    )
  ),
  catalogos = list(
    entidad_a = entidad_a,
    organism_a = tabla(organism_a = c("10", "11", "12", "19", "20", "99"), descrip = c(
      "\u00d3rganos jurisdiccionales", "\u00d3rganos jurisdiccionales - Primera instancia", "\u00d3rganos jurisdiccionales - Segunda instancia",
      "\u00d3rganos jurisdiccionales - No especificado", "\u00d3rganos administrativos y/o unidades administrativas", "No especificado"
    )),
    bieninmu_a = tabla(bieninmu_a = c("10", "11", "12", "99"), descrip = c("Propios", "Rentados", "Otro", "No especificado"))
  ),
  siglas = "_cnije2020"
))

# Edición 2019: delitos por municipio ----------------------------------------------------------
# En Chihuahua, la fila "Resto" (8999) ya cuenta los delitos no identificados (8000) de la
# segunda tabla. Ahumada (8001) está en las dos, sin cantidades. En San Luis Potosí, el "Resto"
# trae un delito más que su desglose
en_2019 <- function(entidad, municipio, valores) {
  tabla(entidad = entidad, ubic_geo = municipio, tipodeli = c("10100", "10200"), totalca1 = valores)
}
escribir_zip_crudo("cnije2019_delitos.zip", entradas(
  datos = list(
    caracgeo = rbind(
      en_2019("08", "8000", c("4", "0")), en_2019("08", "8001", c("", "0")), en_2019("08", "8019", c("50", "6")),
      en_2019("08", "8999", c("12", "3")), en_2019("24", "24028", c("30", "2")), en_2019("24", "24999", c("6", "0"))
    ),
    carageoa = rbind(
      en_2019("08", "8000", c("7", "3")), en_2019("08", "8001", c("0", "0")), en_2019("08", "8002", c("5", "0")), en_2019("08", "8999", c("", "")),
      en_2019("24", "24001", c("3", "0")), en_2019("24", "24002", c("2", "0"))
    )
  ),
  catalogos = list(
    entidad = tabla(entidad = c("08", "24"), descrip = c("Chihuahua", "San Luis Potos\u00ed")),
    tipodeli = tabla(tipodeli = c("10100", "10200"), descrip = c("Homicidio", "Lesiones"))
  ),
  siglas = "_cnije2019",
  diccionario = c(
    "\"Censo Nacional de Impartici\u00f3n de Justicia Estatal 2019", "Tema: Caracter\u00edsticas geogr\u00e1ficas de los delitos\",,,,",
    describe("caracgeo", "Contiene variables que caracterizan a las entidades federativas de acuerdo con los delitos, seg\u00fan tipo y municipio, durante el a\u00f1o 2018."),
    describe("carageoa", "Contiene variables que caracterizan a las entidades federativas de acuerdo con los delitos, seg\u00fan tipo y municipio (complemento), durante el a\u00f1o 2018.")
  )
))

# Edición 2019: actos procesales -----------------------------------------------------------------
escribir_zip_crudo("cnije2019_actos.zip", entradas(
  datos = list(
    autovinc = tabla(
      entidad = rep(c("01", "14"), each = 5), autoproc = rep(c("100", "200", "201", "300", "999"), 2),
      totalca1 = c("200", "40", "6", "250", "10", "900", "70", "0", "980", "10")
    ),
    audgaran = tabla(entidad = c("01", "14"), audijuzg = c("1", "1"), totalca1 = c("300", "1200"))
  ),
  catalogos = list(
    entidad = entidad,
    autoproc = tabla(autoproc = c("100", "200", "201", "300", "999"), descrip = c(
      "Autos de vinculaci\u00f3n a proceso", "Autos de no vinculaci\u00f3n a proceso", "Autos de no vinculaci\u00f3n a proceso - Autos de libertad", "Total",
      "No especificado"
    )),
    audijuzg = tabla(audijuzg = "1", descrip = "Audiencia inicial")
  ),
  siglas = "_cnije2019",
  diccionario = describe("autovinc", "Contiene variables que caracterizan a las entidades federativas de acuerdo con los autos, durante el a\u00f1o 2018.")
))

# Edición 2019: sentenciados -----------------------------------------------------------------------
escribir_zip_crudo("cnije2019_sentenciados.zip", entradas(
  datos = list(
    senconcl = tabla(entidad = clave2, tipsente = "1", sexostt = c("30", "90", "50", "12")),
    senticon = tabla(entidad = clave2, gradpart = "2", sexostt = c("20", "70", "40", "10"))
  ),
  catalogos = list(entidad = entidad),
  siglas = "_cnije2019",
  diccionario = c(
    describe("senconcl", "Contiene variables que caracterizan a los sentenciados, seg\u00fan tipo de sentencia y sexo, durante el a\u00f1o 2018.", abre = " "),
    describe("senticon", "Contiene variables que caracterizan a los sentenciados, seg\u00fan grado de participaci\u00f3n y sexo, durante el a\u00f1o 2018.")
  )
))

# Edición 2018: tocas ------------------------------------------------------------------------------
escribir_zip_crudo("cnije2018_tocas.zip", entradas(
  datos = list(
    tocaingr = tabla(entidad = rep(c("01", "14"), each = 2), materias = rep(c("1", "2"), 2), sis_eott = c("40", "12", "300", "90")),
    toreapci = tabla(entidad = c("01", "14"), sentdefi = c("1", "1"), tocrestt = c("8", "55"))
  ),
  catalogos = list(entidad = entidad, materias = tabla(materias = c("1", "2"), descrip = c("Civil", "Familiar"))),
  siglas = "_cnije2018",
  # Bytes que no son texto
  diccionario = as.raw(rep(c(0xff, 0xfe, 0xfd), 400))
))

# Edición 2017: recursos presupuestales ----------------------------------------------------------------
# En cada entidad, presujur suma lo mismo que preorjur, y presuorg trae los totales de presujur
# (clave 1) y de presuadm (clave 2)
escribir_zip_crudo("cnije2017_presupuesto.zip", entradas(
  datos = list(
    preorjur = tabla(entidad = rep(c("01", "14"), each = 3), org_juad = rep(c("1", "2", "9"), 2), totalpr1 = c("300", "100", "0", "900", "350", "50")),
    presuadm = tabla(entidad = c("01", "14"), fun_oadm = "1", totalpr1 = c("150", "400"), no_aplic = ""),
    presujur = tabla(entidad = rep(c("01", "14"), each = 2), org_mate = rep(c("4", "18"), 2), totalpr1 = c("300", "100", "900", "400"), no_aplic = ""),
    presuorg = tabla(entidad = rep(c("01", "14"), each = 3), tipo_orj = rep(c("1", "2", "9"), 2), totalpr1 = c("400", "150", "20", "1300", "400", "60"))
  ),
  catalogos = list(
    entidad = entidad,
    org_juad = tabla(org_juad = c("1", "2", "3", "9"), descrip = c("\u00d3rganos jurisdiccionales", "\u00d3rganos administrativos", "Total", "No especificado")),
    tipo_orj = tabla(tipo_orj = c("1", "2", "9"), descrip = c("Primera instancia", "Segunda instancia", "No especificado"))
  ),
  separador = "\\",
  diccionario = describe("presuorg", "Contiene el presupuesto de los \u00f3rganos jurisdiccionales, seg\u00fan instancia, durante el a\u00f1o 2016.")
))

# Edición 2016: causas penales en existencia -------------------------------------------------------------
# La pregunta 20405301 desglosa los delitos de la 20405300. En Michoacán, Puebla y Tlaxcala, sus
# filas están dos veces
causas <- function(entidad, veces) {
  detalle <- tabla(entidad = entidad, deli_fc = c("1", "2"), eje_deli = c("10", "11"), estructu = "20405301", tt_delit = c("6", "3"), est_deli = "")
  rbind(
    tabla(entidad = entidad, deli_fc = c("1", "2"), eje_deli = "", estructu = "20405300", tt_delit = c("6", "3"), est_deli = ""),
    if (veces == 2) rbind(detalle, detalle) else detalle
  )
}
escribir_zip_crudo("cnije2016_causas.zip", entradas(
  datos = list(caup_pen = rbind(causas("01", 1), causas("16", 2), causas("21", 2), causas("29", 2))),
  catalogos = list(
    entidad = tabla(entidad = c("01", "16", "21", "29"), descrip = c("Aguascalientes", "Michoac\u00e1n de Ocampo", "Puebla", "Tlaxcala")),
    estructu = tabla(estructu = c("20405300", "20405301"), descrip = c("Delitos, seg\u00fan tipo", "Delitos, seg\u00fan tipo y caracter\u00edsticas")),
    estatus = tabla(estatus = c("1", "2"), descrip = c("Informaci\u00f3n no disponible", "No cuenta con elementos para responder"))
  ),
  separador = "\\",
  diccionario = describe("caup_pen", "Contiene variables que caracterizan a las entidades federativas de acuerdo con las causas penales, al cierre del a\u00f1o 2015.")
))

# Edición 2015: estructura de justicia alternativa ----------------------------------------------------------
centros <- tabla(
  entidad = c("01", "01", "14"), sexo = c("1", "2", "1"), ran_edad = c("1", "2", "2"), estructu = c("50100", "50100", "50100"), tt_pers = c("12", "9", "40")
)
escribir_zip_crudo("cnije2015_alternativa.zip", entradas(
  datos = list(jus_altr = tabla(entidad = clave2, sist_ja = "1", estructu = "50000"), org_rhum = centros),
  catalogos = list(entidad = entidad, ran_edad = "ran_edad,descrip", sexo = tabla(sexo = c("1", "2"), descrip = c("Hombre", "Mujer"))),
  separador = "\\",
  diccionario = describe("org_rhum", "Contiene la estructura organizacional y recursos humanos de Justicia Alternativa, en el a\u00f1o 2014.")
))
escribir_zip(
  "cnije2015_alternativa_dbf.zip",
  tablas = list(
    "Bases_datos/ORG_RHUM.DBF" = tabla(ENTIDAD = "01", SEXO = 1L, RAN_EDAD = 1L, ESTRUCTU = 50100L, TT_PERS = 12L),
    "Catalogos/RAN_EDAD.DBF" = tabla(RAN_EDAD = 1:2, DESCRIP = c("De 18 a 24 a\u00f1os", "De 25 a 29 a\u00f1os")),
    "Catalogos/ENTIDAD.DBF" = tabla(ENTIDAD = clave2, DESCRIP = nombre)
  ),
  otros = list("Descripcion_archivos/descripcion.txt" = "Muestra inventada")
)

# Edición 2014: los dos archivos de justicia alternativa ------------------------------------------------------
escribir_zip(
  "cnije2014_alternativa.zip",
  tablas = list(
    "Estructura_org_rec_hum/Bases_datos/JUS_ALTR.DBF" = tabla(ENTIDAD = clave2, SIST_JA = 1L, ESTRUCTU = 50000L),
    "Estructura_org_rec_hum/Bases_datos/ORG_RHUM.DBF" = tabla(
      ENTIDAD = c("01", "14", "14"), SEXO = c(1L, 1L, 2L), ESTRUCTU = c(50100L, 50100L, 50200L), TT_PERS = c(10L, 25L, 31L)
    ),
    "Estructura_org_rec_hum/Catalogos/ENTIDAD.DBF" = tabla(ENTIDAD = clave2, DESCRIP = nombre),
    "Estructura_org_rec_hum/Catalogos/ESTRUCTU.DBF" = tabla(ESTRUCTU = c(50000L, 50100L, 50200L), DESCRIP = c("Sistema", "Centros", "Personal"))
  ),
  otros = list("Estructura_org_rec_hum/Descripcion_archivos/FD_Estructura_org_rec_hum.pdf" = "Muestra inventada")
)
escribir_zip_crudo("cnije2014_presupuesto.zip", entradas(
  datos = list(r_presup = tabla(ENTIDAD = c("01", "14"), CLAS_OGT = "1", ESTRUCTU = "50300", TT_PRESU = c("800", "2600"))),
  catalogos = list(entidad = tabla(ENTIDAD = clave2, DESCRIP = nombre)),
  separador = "\\",
  diccionario = describe("r_presup", "Contiene los recursos presupuestales con que cont\u00f3 el sistema de Justicia Alternativa, en el a\u00f1o 2013.")
))

# Edición 2012: órganos jurisdiccionales --------------------------------------------------------------------------
# Cada fila de rec_horg es de una pregunta (el personal según sexo, cargo o edad). En los datos
# abiertos, las tres claves valen 1 en todas; las dos versiones suman lo mismo en cada pregunta
personal <- tabla(
  ENTIDAD = rep(c("01", "14"), c(6, 3)), CLAS_PER = c(7L, 7L, 8L, 8L, 9L, 9L, 7L, 8L, 9L), SEXO = c(1L, 2L, NA, NA, NA, NA, 2L, NA, NA),
  CARGO = c(NA, NA, 1L, 4L, NA, NA, NA, 4L, NA), RAN_EDAD = c(NA, NA, NA, NA, 1L, 2L, NA, NA, 2L), TT_PERSO = c(30L, 20L, 35L, 15L, 10L, 40L, 90L, 90L, 90L)
)
sin_claves <- personal
sin_claves[c("SEXO", "CARGO", "RAN_EDAD")] <- 1L
escribir_zip_crudo("cnije2012_jurisdiccionales.zip", entradas(
  datos = list(
    rec_horg = sin_claves,
    e_orga_j = tabla(ENTIDAD = c("01", "14"), TIPO_MAT = "3", TT_ORGJ = c("25", "110"))
  ),
  catalogos = list(
    entidad = tabla(ENTIDAD = clave2, DESCRIP = nombre),
    clas_per = tabla(CLAS_PER = c("7", "8", "9"), DESCRIP = paste("Personal, seg\u00fan", c("sexo", "cargo", "edad"))),
    sexo = tabla(SEXO = c("1", "2"), DESCRIP = c("Hombre", "Mujer"))
  ),
  raiz = "organos_jurisdiccionales_cnije2012/",
  diccionario = c(
    describe("rec_horg", "Contiene los recursos humanos de los \u00f3rganos jurisdiccionales, al cierre del a\u00f1o 2011."),
    describe("rec_porg", "Contiene los recursos presupuestales de los \u00f3rganos jurisdiccionales, durante el a\u00f1o 2011."),
    describe("e_orga_j", "Contiene los \u00f3rganos jurisdiccionales, al cierre del a\u00f1o 2011.")
  )
))
raiz <- "Organos jurisdiccionales/"
escribir_zip(
  "cnije2012_jurisdiccionales_dbf.zip",
  tablas = stats::setNames(list(
    personal, tabla(ENTIDAD = c("01", "14"), CLAS_PJ = 1L, CLAS_OGT = 1L, PPTO_E = c(5000L, 21000L)),
    tabla(ENTIDAD = clave2, DESCRIP = nombre), tabla(RAN_EDAD = 1:2, DESCRIP = c("De 18 a 24 a\u00f1os", "De 25 a 29 a\u00f1os"))
  ), paste0(raiz, c("Bases de datos/REC_HORG.DBF", "Bases de datos/REC_PORG.DBF", "Catalogos/ENTIDAD.DBF", "Catalogos/RAN_EDAD.DBF"))),
  otros = stats::setNames(list("Muestra inventada"), paste0(raiz, "descripcion.txt"))
)

# Edición 2012: Consejo de la Judicatura -----------------------------------------------------------------------------
escribir_zip_crudo("cnije2012_consejo.zip", entradas(
  datos = list(
    comi_cj = tabla(ENTIDAD = rep(c("01", "14"), each = 3), FUN_COMI = rep(c("1", "2", "9"), 2), ESTATUS = c("3", "1", "", "6", "2", "1"), TT_COMI = c("0", "0", "2", "0", "0", "0")),
    conse_cj = tabla(ENTIDAD = c("01", "14"), ESTATUS = c("0", "0"), TT_CONS = c("3", "5"))
  ),
  catalogos = list(
    entidad = tabla(ENTIDAD = clave2, DESCRIP = nombre),
    estatus = tabla(ESTATUS = c("0", "1", "2", "3"), DESCRIP = c("No aplica (NA)", "Informaci\u00f3n no disponible (ND)", "No cuenta con elementos para responder (NS)", "No realiza ninguna de las opciones"))
  ),
  raiz = "consejo_de_la_judicatura_cnije2012/",
  diccionario = describe("comi_cj", "Contiene las comisiones del Consejo de la Judicatura, seg\u00fan funci\u00f3n, en 2012.")
))

# Edición 2012: expedientes ingresados -----------------------------------------------------------------------------------
# Cada fila es de una sola pregunta, que está en una de las tres columnas
escribir_zip_crudo("cnije2012_ingresos.zip", entradas(
  datos = list(
    exp_ing = tabla(
      ENTIDAD = c("01", "01", "01", "14", "14", "14"), CLAS_DEL = c("5", "", "", "5", "18", ""), CLAS_VIC = c("", "19", "", "", "", "19"),
      CLAS_PRO = c("", "", "21", "", "", ""), UBIC_GEO = c("", "", "", "", "14039", ""), TT_DELR = c("40", "", "", "160", "90", ""),
      TT_VICR = c("", "45", "", "", "", "170"), TT_PROS = c("", "", "50", "", "", "")
    )
  ),
  catalogos = list(
    entidad = tabla(ENTIDAD = clave2, DESCRIP = nombre),
    clas_del = tabla(CLAS_DEL = c("5", "18"), DESCRIP = c("Delitos, seg\u00fan instancia", "Delitos, seg\u00fan municipio")),
    clas_vic = tabla(CLAS_VIC = "19", DESCRIP = "V\u00edctimas, seg\u00fan sexo"), clas_pro = tabla(CLAS_PRO = "21", DESCRIP = "Procesados, seg\u00fan sexo")
  ),
  raiz = "expedientes_y_asuntos_ingresados_en_materia_penal_cnije2012/",
  diccionario = describe("exp_ing", "Contiene los expedientes ingresados y los asuntos abiertos, durante el a\u00f1o 2011.")
))

# Edición 2011: ejercicio de funciones específicas ------------------------------------------------------------------------
# Lo que trae cada columna, con su nombre correcto: cinco filas, cada una de una función. Los
# nombres se cambian como los cambió el INEGI
correctos <- tabla(
  UBIC_GEO = c("01", "01", "14", "14", "31"), EJER_FC = c("1", "", "3", "", ""), INF_REGI = c("", "2", "", "", ""), DES_FEG = c("", "", "", "5", ""),
  EJER_PE = c("", "", "", "", "10"), INF_AREA = c("4", "", "", "", ""), SIS_INFR = c("", "6", "", "", ""), ESTATUS = c("", "", "0", "", ""),
  MT_NARCO = c("", "", "", "7", ""), REG_ACT = c("", "", "", "", "1"), ACT_EGEO = c("2", "", "", "", ""), ATRB_DES = c("", "1", "", "", "")
)
names(correctos) <- c("UBIC_GEO", "MT_NARCO", "EJER_FC", "EJER_PE", "ATRB_DES", "ACT_EGEO", "DES_FEG", "INF_AREA", "REG_ACT", "INF_REGI", "SIS_INFR", "ESTATUS")
escribir_zip_crudo("cnije2011_funciones.zip", entradas(
  datos = list(ejfn_esp = correctos),
  catalogos = list(
    ubic_geo = tabla(UBIC_GEO = clave2, DES_ENT = nombre),
    ejer_fc = tabla(EJER_FC = c("1", "3"), DESCRIP = c("Auditor\u00edas", "Quejas")), estatus = tabla(ESTATUS = "0", DESCRIP = "No aplica")
  ),
  raiz = bytes_dos("ejercicio_de_funciones_espec\u00edficas_cnije2011/"),
  diccionario = describe("ejfn_esp", "Contiene el ejercicio de funciones espec\u00edficas en el Poder Judicial, en 2011.")
))

message("Escritos ", length(list.files(destino)), " archivos en ", destino)
