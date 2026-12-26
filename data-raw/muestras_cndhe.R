# Genera los archivos de muestra con los que se prueba cndhe() sin conexion
# (tests/testthat/fixtures/cndhe).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cndhe.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional
# de Derechos Humanos Estatal (CNDHE), que se reviso el 25 de diciembre de 2026
# en los 174 zip de datos abiertos del INEGI. Cada muestra reproduce una de las
# formas que la funcion debe leer:
#
#   cndhe2025_quejas         Edicion 2025: la clave de la entidad en "cvegeo" y
#                            "cve_ent", indice, diccionario por tabla y catalogo
#                            de entidades con tres columnas.
#   cndhe2025_archivos       Edicion 2025: el archivo de un organismo esta en otra
#                            entidad; coordenadas con cero a la izquierda.
#   cndhe2023_hechos         Edicion 2023: "entidad_a" sin ceros, "enticve1" y
#                            "municve1", que en una tabla trae pegada la clave de
#                            la entidad ("5001").
#   cndhe2021_hechos         Edicion 2021: listas de municipios en dos tablas y en
#                            cuatro, con las columnas repartidas, y la clave
#                            "99997" (no especificado).
#   cndhe2020_capacitacion   Edicion 2020: lista de municipios en dos tablas. En
#                            una entidad, el desglose solo trae cantidades en la
#                            clave "no especificado" (997).
#   cndhe2019_funciones      Edicion 2019: letras con acento danadas en una tabla y
#                            en el catalogo de entidades.
#   cndhe2018_estructura     Edicion 2018: coordenadas con varias notaciones y
#                            catalogo de entidades danado.
#   cndhe2017_estructura     Edicion 2017: nombres cortos sin sufijo, "\" como
#                            separador, y el diccionario y los catalogos de una
#                            tabla que no esta en el zip (desccons).
#   cndhe2017_estructura_dbf Edicion 2017: los microdatos del mismo tema, en DBF,
#                            que si traen esa tabla.
#
# Los archivos reales del CNDHE traen nombres, telefonos y correos de servidoras y
# servidores publicos: aqui no hay ninguno.
#
# Las entradas con "\" se guardan asi solo si el script corre en Linux o macOS: en
# Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cndhe")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

cantidad <- "0-999999999999999, NA, NSS, ND, NP, NULL"
diccionario <- function(columna, descripcion, origen) {
  tabla(COLUMNA = columna, DESCRIPCION = descripcion, ORIGEN = origen, TIPO_DATO = "Car\u00e1cter",
        LONGITUD = "20", CODIGO_VALIDO = cantidad)
}
indice <- function(...) {
  contenido <- c(...)
  tabla(ARCHIVO = names(contenido), CONTENIDO = unname(contenido))
}
# Rutas dentro del zip de una edicion con siglas en los nombres
rutas <- function(edicion, carpeta, nombres, antes = "") {
  paste0(carpeta, "/", antes, nombres, "_cndhe", edicion, ".csv")
}
con_rutas <- function(edicion, datos, catalogos = list(), diccionarios = list(), indice = NULL) {
  tablas <- c(
    stats::setNames(datos, rutas(edicion, "conjunto_de_datos", names(datos))),
    stats::setNames(catalogos, if (length(catalogos) > 0) rutas(edicion, "catalogos", names(catalogos))),
    stats::setNames(diccionarios, if (length(diccionarios) > 0) {
      rutas(edicion, "diccionario_de_datos", names(diccionarios), "diccionario_de_datos_")
    })
  )
  if (!is.null(indice)) {
    tablas[[rutas(edicion, "conjunto_de_datos", "0_indice")]] <- indice
  }
  tablas
}

# Edicion 2025: solicitudes de queja --------------------------------------------------
escribir_zip(
  "cndhe2025_quejas.zip",
  tablas = con_rutas(
    2025,
    indice = indice(
      m2s3p1 = "Solicitudes de queja recibidas por el organismo p\u00fablico de derechos humanos, seg\u00fan forma de recepci\u00f3n, durante el a\u00f1o 2024.",
      m2s3p2 = "Solicitudes de queja recibidas por el organismo p\u00fablico de derechos humanos, seg\u00fan medio de recepci\u00f3n, durante el a\u00f1o 2024."
    ),
    datos = list(
      # Una fila por entidad
      m2s3p1 = tabla(
        cvegeo = c("01", "14", "19", "30"), cve_ent = c("01", "14", "19", "30"),
        freceptt = c("60", "210", "90", "85"), frecep1 = c("50", "200", "90", "80"),
        frecep2 = c("10", "NSS", "0", "5"), frecep4 = c("0", "10", "0", "NA")
      ),
      # Una fila por entidad y medio de recepcion
      m2s3p2 = tabla(
        cvegeo = rep(c("01", "14", "19", "30"), each = 2), cve_ent = rep(c("01", "14", "19", "30"), each = 2),
        meingque_f = rep(c("1", "6"), 4), totalca1 = c("40", "20", "150", "60", "0", "90", "80", "5")
      )
    ),
    catalogos = list(
      cve_ent = tabla(
        cvegeo = c("01", "14", "19", "30", "99"), cve_ent = c("01", "14", "19", "30", "99"),
        nom_ent = c("Aguascalientes", "Jalisco", "Nuevo Le\u00f3n", "Veracruz de Ignacio de la Llave", "No especificado")
      ),
      meingque_f = tabla(
        meingque_f = c("0", "1", "6"), descrip = c("No aplica", "Personalmente y por escrito", "N\u00famero telef\u00f3nico")
      )
    ),
    diccionarios = list(
      m2s3p1 = diccionario(
        c("cvegeo", "cve_ent", "freceptt", "frecep1", "frecep2", "frecep4"),
        c("Clave geoestad\u00edstica concatenada", "Clave del AGEE", "Total", "Recibidas directamente",
          "Remitidas por los organismos p\u00fablicos de derechos humanos", "Otra forma de recepci\u00f3n"),
        "SECC III 3.1"
      ),
      m2s3p2 = diccionario(
        c("cvegeo", "cve_ent", "meingque_f", "totalca1"),
        c("Clave geoestad\u00edstica concatenada", "Clave del AGEE", "Medios de recepci\u00f3n", "Solicitudes de queja recibidas"),
        "SECC III 3.2"
      )
    )
  ),
  otros = list("readme.txt" = "Muestra inventada", "metadatos/metadatos_cndhe_2025.txt" = "Muestra inventada")
)

# Edicion 2025: archivos. El de la entidad 09 esta en la entidad 15 ----------------------
escribir_zip(
  "cndhe2025_archivos.zip",
  tablas = con_rutas(
    2025,
    indice = indice(
      m1s11p3 = "Archivos con los que cont\u00f3 el organismo p\u00fablico de derechos humanos, seg\u00fan caracter\u00edsticas, al cierre del a\u00f1o 2024."
    ),
    datos = list(
      m1s11p3 = tabla(
        cvegeo = c("09", "09", "15"), cve_ent = c("09", "15", "15"), numeral = c("1", "2", "1"),
        municve1 = c("015", "033", "106"), municip1 = c("CUAUHT\u00c9MOC", "ECATEPEC DE MORELOS", "TOLUCA"),
        latitud1 = c("19.430000", "19.600000", "19.290000"), longitu1 = c("-099.130000", "-099.050000", "-099.650000")
      )
    ),
    catalogos = list(cve_ent = tabla(cvegeo = c("09", "15"), cve_ent = c("09", "15"), nom_ent = c("Ciudad de M\u00e9xico", "M\u00e9xico"))),
    diccionarios = list(m1s11p3 = diccionario(
      c("cvegeo", "cve_ent", "numeral", "municve1", "municip1", "latitud1", "longitu1"),
      c("Clave geoestad\u00edstica concatenada", "Clave del AGEE", "Identificador", "Clave del municipio",
        "Nombre del municipio", "Latitud", "Longitud"),
      "SECC XI 11.3"
    ))
  )
)

# Edicion 2023: hechos violatorios. En m2s9p3, dos entidades traen la clave del
# municipio pegada a la de la entidad ------------------------------------------------------
escribir_zip(
  "cndhe2023_hechos.zip",
  tablas = con_rutas(
    2023,
    indice = indice(
      m2s9p1 = "Hechos violatorios de derechos humanos seleccionados, seg\u00fan municipio de ocurrencia y tipo de hecho violatorio, durante el a\u00f1o 2022.",
      m2s9p3 = "Hechos violatorios de derechos humanos seleccionados atribuibles a las instituciones de impartici\u00f3n de justicia, seg\u00fan municipio de ocurrencia, durante el a\u00f1o 2022."
    ),
    datos = list(
      m2s9p1 = tabla(
        entidad_a = c("1", "5", "5", "14"), enticve1 = c("01", "05", "05", "14"), numeral = c("1", "1", "2", "1"),
        municve1 = c("001", "030", "035", "039"), municip1 = c("AGUASCALIENTES", "SALTILLO", "TORRE\u00d3N", "GUADALAJARA"),
        hevidh1 = c("0", "2", "1", "NSS")
      ),
      m2s9p3 = tabla(
        entidad_a = c("1", "1", "5", "5", "14", "14"), enticve1 = c("01", "01", "05", "05", "14", "14"),
        numeral = c("1", "2", "1", "2", "1", "2"), municve1 = c("001", "999", "5030", "5035", "14039", "14999"),
        municip1 = c("AGUASCALIENTES", "NO IDENTIFICADO", "SALTILLO", "TORRE\u00d3N", "GUADALAJARA", "NO IDENTIFICADO"),
        pjfehv1 = c("0", "0", "3", "0", "1", "0")
      )
    ),
    catalogos = list(entidad_a = tabla(entidad_a = c("1", "5", "14"), descrip = c("Aguascalientes", "Coahuila de Zaragoza", "Jalisco")))
  )
)

# Edicion 2021: listas de municipios por partes ----------------------------------------------
# La entidad 06 cabe en la tabla principal. La 19 repite en el desglose las claves 998
# y 999, sin datos. La clave "99997" (no especificado) viene en una sola entidad.
hechos_clave <- function(...) {
  filas <- do.call(rbind, strsplit(c(...), "|", fixed = TRUE))
  tabla(entidad_a = filas[, 1], ubicageo_c = filas[, 2], municip1 = filas[, 3])
}
principal <- hechos_clave(
  "5|5030|SALTILLO", "5|5035|TORREON", "5|5998|RESTO DE LOS MUNICIPIOS", "5|5999|NO IDENTIFICADO",
  "6|6001|ARMER\u00cdA", "6|6002|COLIMA", "6|6999|NO IDENTIFICADO", "6|99997|NO ESPECIFICADO",
  "19|19039|MONTERREY", "19|19998|RESTO DE LOS MUNICIPIOS", "19|19999|NO IDENTIFICADO"
)
# En dos de las tres tablas de m2s9p2, el nombre de un municipio lleva acento
con_acento <- principal
con_acento$municip1[2] <- "TORRE\u00d3N"
desglose <- hechos_clave("5|5001|ABASOLO", "5|5005|CANDELA", "19|19001|ABASOLO", "19|19048|SANTA CATARINA")
desglose_especial <- hechos_clave(
  "5|5001|ABASOLO", "5|5005|CANDELA", "19|19001|ABASOLO", "19|19048|SANTA CATARINA",
  "19|19998|RESTO DE LOS MUNICIPIOS", "19|19999|NO IDENTIFICADO"
)
columnas_clave <- c("entidad_a", "ubicageo_c", "municip1")
descripciones_clave <- c("Entidad federativa", "Municipio", "Nombre del municipio o demarcaci\u00f3n territorial")
escribir_zip(
  "cndhe2021_hechos.zip",
  tablas = con_rutas(
    2021,
    indice = indice(
      m2s9p1 = "Hechos violatorios, seg\u00fan municipio de ocurrencia y tipo de hecho violatorio, durante el a\u00f1o 2020.",
      m2s9p1a = "Hechos violatorios, seg\u00fan municipio de ocurrencia y tipo de hecho violatorio, durante el a\u00f1o 2020.",
      m2s9p2a = "Hechos violatorios atribuibles a las instituciones del \u00e1mbito federal, durante el a\u00f1o 2020.",
      m2s9p2b = "Hechos violatorios atribuibles a las instituciones del \u00e1mbito estatal, durante el a\u00f1o 2020.",
      m2s9p2c = "Hechos violatorios atribuibles a las instituciones del \u00e1mbito municipal, durante el a\u00f1o 2020.",
      m2s9p2d = "Hechos violatorios atribuibles a las instituciones, seg\u00fan \u00e1mbito de gobierno, durante el a\u00f1o 2020.",
      m2s9p3 = "Hechos violatorios atribuibles a las instituciones de impartici\u00f3n de justicia, durante el a\u00f1o 2020.",
      m2s9p3a = "Hechos violatorios atribuibles a las instituciones de impartici\u00f3n de justicia, durante el a\u00f1o 2020.",
      m2s9p4 = "Hechos violatorios, seg\u00fan autoridad se\u00f1alada como responsable, durante el a\u00f1o 2020."
    ),
    datos = list(
      m2s9p1 = cbind(
        principal,
        tabla(hevidh1 = c("1", "2", "4", "0", "0", "1", "0", "", "3", "2", "0"),
              hevidh2 = c("0", "0", "1", "NSS", "0", "0", "0", "", "0", "0", "0"))
      ),
      m2s9p1a = cbind(desglose, tabla(hevidh1 = c("3", "1", "2", "0"), hevidh2 = c("0", "1", "0", "0"))),
      m2s9p2a = cbind(
        principal,
        tabla(hvicrf1 = c("1", "0", "2", "0", "0", "0", "0", "", "1", "0", "0"),
              hvicrf2 = c("0", "0", "0", "0", "NA", "NA", "NA", "", "0", "0", "0"))
      ),
      m2s9p2b = cbind(con_acento, tabla(hvicoe1 = c("0", "3", "5", "0", "0", "0", "0", "", "0", "1", "0"))),
      m2s9p2c = cbind(con_acento, tabla(hvicom1 = c("0", "0", "0", "0", "1", "0", "0", "", "2", "4", "0"))),
      m2s9p2d = cbind(
        desglose_especial,
        tabla(hevcon1 = c("2", "0", "0", "0", "NSS", "NSS"), hevcon2 = c("0", "0", "0", "0", "NSS", "NSS"),
              hevcon3 = c("1", "4", "1", "0", "NSS", "NSS"), hevcon4 = c("0", "0", "1", "3", "NSS", "NSS"))
      ),
      m2s9p3 = cbind(principal, tabla(hevcpr1 = c("0", "0", "1", "0", "0", "0", "0", "", "0", "0", "0"))),
      m2s9p3a = cbind(desglose, tabla(hevcpr1 = c("0", "1", "0", "0"))),
      m2s9p4 = tabla(entidad_a = c("5", "6", "19"), totalca1 = c("12", "2", "NSS"))
    ),
    catalogos = list(
      entidad_a = tabla(entidad_a = c("5", "6", "19"), descrip = c("Coahuila de Zaragoza", "Colima", "Nuevo Le\u00f3n")),
      ubicageo_c = tabla(
        ubicageo_c = c("0", "5030", "19039", "99997"), entidad = c("00", "05", "19", "99"),
        descenti = c("No aplica", "Coahuila de Zaragoza", "Nuevo Le\u00f3n", "No especificado"),
        municipi = c("00000", "05030", "19039", "99997"), descmpio = c("No aplica", "Saltillo", "Monterrey", "No especificado")
      )
    ),
    diccionarios = list(
      m2s9p1 = diccionario(c(columnas_clave, "hevidh1", "hevidh2"), c(descripciones_clave, "Desaparici\u00f3n forzada", "Tortura"), "SECC IX 9.1"),
      m2s9p1a = diccionario(c(columnas_clave, "hevidh1", "hevidh2"), c(descripciones_clave, "Desaparici\u00f3n forzada", "Tortura"), "SECC IX 9.1"),
      m2s9p2a = diccionario(
        c(columnas_clave, "hvicrf1", "hvicrf2"),
        c(descripciones_clave, "\u00c1mbito federal - Desaparici\u00f3n forzada", "\u00c1mbito federal - Tortura"), "SECC IX 9.2"
      ),
      m2s9p2b = diccionario(c(columnas_clave, "hvicoe1"), c(descripciones_clave, "\u00c1mbito estatal - Desaparici\u00f3n forzada"), "SECC IX 9.2"),
      m2s9p2c = diccionario(c(columnas_clave, "hvicom1"), c(descripciones_clave, "\u00c1mbito municipal - Desaparici\u00f3n forzada"), "SECC IX 9.2"),
      m2s9p2d = diccionario(
        c(columnas_clave, "hevcon1", "hevcon2", "hevcon3", "hevcon4"),
        c(descripciones_clave, "\u00c1mbito federal - Desaparici\u00f3n forzada", "\u00c1mbito federal - Tortura",
          "\u00c1mbito estatal - Desaparici\u00f3n forzada", "\u00c1mbito municipal - Desaparici\u00f3n forzada"),
        "SECC IX 9.2"
      ),
      m2s9p3 = diccionario(c(columnas_clave, "hevcpr1"), c(descripciones_clave, "Poder Judicial"), "SECC IX 9.3"),
      m2s9p3a = diccionario(c(columnas_clave, "hevcpr1"), c(descripciones_clave, "Poder Judicial"), "SECC IX 9.3"),
      m2s9p4 = diccionario(c("entidad_a", "totalca1"), c("Entidad federativa", "Hechos violatorios"), "SECC IX 9.4")
    )
  )
)

# Edicion 2020: capacitacion ---------------------------------------------------------------------
# En la entidad 08, el organismo no supo en que municipios fueron los eventos de la
# fila "Resto": el desglose los trae en la clave 8997, que en la principal esta vacia.
escribir_zip(
  "cndhe2020_capacitacion.zip",
  tablas = con_rutas(
    2020,
    indice = indice(
      m2p3 = "Eventos de capacitaci\u00f3n y difusi\u00f3n, seg\u00fan modalidad, durante el a\u00f1o 2019.",
      m2p7 = "Eventos de capacitaci\u00f3n y difusi\u00f3n, seg\u00fan municipio de ocurrencia, durante el a\u00f1o 2019.",
      m2p7a = "Eventos de capacitaci\u00f3n y difusi\u00f3n, seg\u00fan municipio de ocurrencia, durante el a\u00f1o 2019."
    ),
    datos = list(
      m2p3 = tabla(entidad_a = c("1", "8", "20"), totalca1 = c("30", "73", "21"), eventos1 = c("30", "70", "NA")),
      m2p7 = tabla(
        entidad_a = rep(c("1", "8", "20"), c(4, 5, 5)),
        ubicageo_b = c("1001", "1002", "1997", "1999", "8019", "8037", "8997", "8998", "8999",
                       "20039", "20067", "20997", "20998", "20999"),
        totalca1 = c("20", "10", "", "0", "6", "4", "", "63", "NSS", "1", "15", "", "5", "0"),
        spposett = c("900", "150", "", "0", "200", "90", "", "1344", "10", "25", "600", "", "120", "0"),
        sppose1 = c("400", "50", "", "0", "100", "40", "", "696", "4", "10", "300", "", "60", "0")
      ),
      m2p7a = tabla(
        entidad_a = rep(c("8", "20"), c(3, 4)), ubicageo_b = c("8001", "8002", "8997", "20001", "20002", "20570", "20997"),
        totalca1 = c("NSS", "NSS", "63", "2", "3", "0", ""), spposett = c("0", "0", "1344", "50", "70", "0", ""),
        sppose1 = c("0", "0", "696", "20", "NSS", "0", "")
      )
    ),
    catalogos = list(entidad_a = tabla(entidad_a = c("1", "8", "20"), descrip = c("Aguascalientes", "Chihuahua", "Oaxaca"))),
    diccionarios = list(
      m2p3 = diccionario(c("entidad_a", "totalca1", "eventos1"), c("Entidad federativa", "Total", "Presenciales"), "SECC I. 3"),
      m2p7 = diccionario(
        c("entidad_a", "ubicageo_b", "totalca1", "spposett", "sppose1"),
        c("Entidad federativa", "Municipio", "Eventos realizados", "Total", "Total - Hombres"), "SECC I. 7"
      ),
      m2p7a = diccionario(
        c("entidad_a", "ubicageo_b", "totalca1", "spposett", "sppose1"),
        c("Entidad federativa", "Municipio", "Eventos realizados", "Total", "Total - Hombres"), "SECC I. 7"
      )
    )
  )
)

# Ediciones 2018 y 2019: letras con acento danadas ---------------------------------------------------
# El texto se escribio en Windows-1252 y se leyo como si estuviera en la pagina 850
danar <- function(texto) {
  bytes <- iconv(enc2utf8(texto), from = "UTF-8", to = "CP1252", toRaw = TRUE)
  iconv(vapply(bytes, rawToChar, character(1)), from = "CP850", to = "UTF-8")
}
entidades <- tabla(
  entidad = c("01", "09", "15", "16", "19", "22", "24"),
  descrip = c("Aguascalientes", "Ciudad de M\u00e9xico", "M\u00e9xico", "Michoac\u00e1n de Ocampo", "Nuevo Le\u00f3n",
              "Quer\u00e9taro", "San Luis Potos\u00ed")
)
entidades$descrip <- danar(entidades$descrip)
escribir_zip(
  "cndhe2019_funciones.zip",
  tablas = con_rutas(
    2019,
    datos = list(
      funcespe = tabla(
        entidad = c("01", "16", "19"), numeral = c("1", "1", "1"),
        nombre1 = danar(c("COORDINACI\u00d3N DE COMUNICACI\u00d3N", "SECRETAR\u00cdA T\u00c9CNICA", "UNIDAD DE NI\u00d1EZ Y \u00c1REAS P\u00daBLICAS")),
        ejercfun = c("1", "2", "NSS")
      ),
      infoesta = tabla(entidad = c("01", "16", "19"), estadidh = c("1", "0", "3"))
    ),
    catalogos = list(entidad = entidades)
  )
)
escribir_zip(
  "cndhe2018_estructura.zip",
  tablas = con_rutas(
    2018,
    datos = list(
      oficcent = tabla(
        entidad = c("01", "09", "19"), latitud = c("21.880000", "19 21 15", "25\u00b040'30\""),
        longitud = c("-102.290000", "99 10 30", "-100.310000"), totalca1 = c("3", "12", "5")
      )
    ),
    catalogos = list(entidad = entidades)
  )
)

# Edicion 2017: una tabla que solo esta en los microdatos ----------------------------------------------
# El zip en CSV usa "\" como separador: se escribe byte por byte
escribir_zip_crudo("cndhe2017_estructura.zip", list(
  list(nombre = charToRaw("conjunto_de_datos\\"), contenido = raw()),
  list(
    nombre = charToRaw("conjunto_de_datos\\unidadmi.csv"),
    contenido = c("entidad,numeral,tipunida", "01,1,2", "14,1,1", "14,2,3")
  ),
  list(nombre = charToRaw("conjunto_de_datos\\oficfora.csv"), contenido = c("entidad,totalofi", "14,7", "19,NS")),
  list(nombre = charToRaw("catalogos\\entidad.csv"), contenido = c("entidad,descrip", "01,Aguascalientes", "14,Jalisco", "19,Nuevo Le\u00f3n")),
  list(nombre = charToRaw("catalogos\\sexo_ns.csv"), contenido = c("sexo_ns,descrip", "1,Hombre", "2,Mujer", "9,No se sabe")),
  list(
    nombre = charToRaw("diccionario_de_datos\\diccionario_de_datos_estruc_organizacional_cndhe2017.csv"),
    contenido = c("\"Archivo: DESCCONS.dbf (Muestra inventada)\",,,,,,,,", "1,ENTIDAD,,Clave de la entidad,Num\u00e9rico,2,1,,")
  ),
  list(nombre = charToRaw("metadatos\\metadatos_cndhe_2017.txt"), contenido = "Muestra inventada")
))
escribir_zip(
  "cndhe2017_estructura_dbf.zip",
  tablas = list(
    "Bases_Datos/DESCCONS.DBF" = tabla(
      ENTIDAD = c(1L, 14L, 14L), SEXO_NS = c(2L, 1L, 9L), NRANGEDA = c(5L, NA, 7L),
      FECHAINI = c("01/2015", "NSS", "06/2016")
    ),
    "Bases_Datos/UNIDADMI.DBF" = tabla(ENTIDAD = c(1L, 14L, 14L), NUMERAL = c(1L, 1L, 2L), TIPUNIDA = c(2L, 1L, 3L)),
    "Bases_Datos/OFICFORA.DBF" = tabla(ENTIDAD = c(14L, 19L), TOTALOFI = c("7", "NS"))
  ),
  otros = list("Metadatos/metadatos_cndhe_2017.txt" = "Muestra inventada")
)

message("Muestras escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
