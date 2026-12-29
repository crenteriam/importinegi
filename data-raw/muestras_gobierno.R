# Genera los archivos de muestra con los que se prueba cngmd() sin
# conexion (tests/testthat/fixtures/gobierno).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_gobierno.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional
# de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de Mexico
# (CNGMD), que se reviso el 22 de noviembre de 2026 en el indice de los zip del
# INEGI: un zip por tema con las tablas en conjunto_de_datos/, un catalogo por
# variable codificada en catalogos/ y el diccionario en diccionario_de_datos/.
# Cada muestra reproduce una de las formas que la funcion debe leer:
#
#   cngmd2025_ayuntamientos  Edicion 2025: una tabla por pregunta (m1s1p3),
#                            indice de tablas, diccionario por tabla, clave
#                            cvegeo y siglas NA, NSS, ND y NP.
#   cngmd2021_alcaldias      Edicion 2021: rutas con "\" como separador y
#                            clave ubicageo_c como numero. Una tabla sin clave.
#   cngmd2019_actividad      Carpeta "conjunto_de datos" (con espacio), tablas
#                            con el sufijo _cngmd2019 y sin catalogos.
#   cngmd2015_estructura     Carpeta de datos dentro de otra carpeta y
#                            diccionario que no es una tabla.
#   cngmd2011_comisiones     Edicion 2011 en CSV: cinco tablas con nombre corto.
#   cngmd2011_agua           Edicion 2011 en DBF (modulo sin datos abiertos), con
#                            la clave "folio..." y letras con acento danadas.
#   cngmd2021_agua           Clave "folio" como numero, una tabla sin clave,
#                            numeros sin parte entera y marcas de "no aplica".
#   cngmd2023_agua           Clave "mnpio".
#   cngmd2019_residuos       Decimales con coma y un diccionario con forma de
#                            reporte, que describe cada tabla.
#   cngmd2013_recursos       Edicion 2013: dos tablas que reunen varias preguntas
#                            del cuestionario (columna estructu) y un diccionario
#                            con forma de reporte, en la pagina de codigos de
#                            Windows, que no describe todas las tablas.
#   cngmd2015_estadistica    Edicion 2015: cada fila de esta_geo viene dos veces, y
#                            los catalogos estan en la carpeta "catalogo".
#   cngmd2021_disposicion    Edicion 2021: delitos y faltas civicas, con el total de
#                            algunos y con su desglose.
#
# Las rutas con "\" se guardan asi solo si el script corre en Linux o macOS: en
# Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "gobierno")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

sexo <- tabla(sexo_i = c("1", "2", "9"), descrip = c("Hombre", "Mujer", "No identificado"))

# Edicion 2025 --------------------------------------------------------------------
escribir_zip(
  "cngmd2025_ayuntamientos.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_cngmd2025.csv" = tabla(
      ARCHIVO = c("m1s1p1", "m1s1p3", "m1s1p12a"),
      CONTENIDO = c(
        "Reconocimiento de la figura de persona presidenta municipal en el municipio, al cierre del 2024.",
        "Personas s\u00edndicas que integraban el Ayuntamiento, seg\u00fan caracter\u00edsticas, al cierre del a\u00f1o 2024.",
        "Presupuesto ejercido por las personas integrantes del Ayuntamiento, seg\u00fan tipo de integrante, durante el a\u00f1o 2023."
      )
    ),
    "conjunto_de_datos/m1s1p1_cngmd2025.csv" = tabla(
      cvegeo = c("01001", "06002", "14039", "14120"),
      cve_ent = c("01", "06", "14", "14"),
      cve_mun = c("001", "002", "039", "120"),
      recono_i = c("1", "1", "1", "2")
    ),
    "conjunto_de_datos/m1s1p3_cngmd2025.csv" = tabla(
      cvegeo = c("01001", "06002", "06002", "14039", "14120"),
      cve_ent = c("01", "06", "06", "14", "14"),
      cve_mun = c("001", "002", "002", "039", "120"),
      numeral = c("1", "1", "2", "1", "1"),
      nombre1 = c("Mar\u00eda", "Jos\u00e9", "Luc\u00eda", "NP", "\u00c1ngel"),
      sexo_i = c("2", "1", "2", "9", "1"),
      edades = c("45", "NSS", "38", "NA", "52"),
      totalca1 = c("2", "NP", "ND", "NA", "1"),
      ingreso = c("35000.50", "NA", "28000", "0", "41250.75")
    ),
    "conjunto_de_datos/m1s1p12a_cngmd2025.csv" = tabla(
      cvegeo = c("01001", "06002", "14039", "14120"),
      cve_ent = c("01", "06", "14", "14"),
      cve_mun = c("001", "002", "039", "120"),
      tipo_int = c("1", "1", "2", "3"),
      presupue = c("1234567.50", "NA", "0", "250000")
    ),
    "catalogos/sexo_i.csv" = sexo,
    "catalogos/recono_i.csv" = tabla(recono_i = c("1", "2"), descrip = c("S\u00ed", "No")),
    "catalogos/cvegeo.csv" = tabla(
      cvegeo = c("1001", "6002", "14039", "14120"),
      descrip = c("Aguascalientes", "Colima", "Guadalajara", "Zapopan")
    ),
    "diccionario_de_datos/diccionario_de_datos_m1s1p1_cngmd2025.csv" = tabla(
      COLUMNA = c("cvegeo", "recono_i"),
      DESCRIPCION = c("Clave geoestad\u00edstica del municipio", "Reconocimiento de la figura"),
      ORIGEN = c("", "recono_i"), TIPO_DATO = c("Texto", "Entero"), LONGITUD = c("5", "1"),
      CODIGO_VALIDO = c("", "1, 2")
    ),
    "diccionario_de_datos/diccionario_de_datos_m1s1p3_cngmd2025.csv" = tabla(
      COLUMNA = c("cvegeo", "sexo_i", "edades"),
      DESCRIPCION = c("Clave geoestad\u00edstica del municipio", "Sexo de la persona", "Edad en a\u00f1os"),
      ORIGEN = c("", "sexo_i", ""), TIPO_DATO = c("Texto", "Entero", "Entero"), LONGITUD = c("5", "1", "3"),
      CODIGO_VALIDO = c("", "1, 2, 9", "18-98, NSS, NA")
    )
  ),
  otros = list(
    "diccionario_de_datos/readme.txt" = c("NSS: No cuenta con elementos para responder", "NA: No aplica",
                                          "ND: Informacion no disponible", "NP: No publicable"),
    "metadatos/metadatos_cngmd_2025.txt" = "Censo Nacional de Gobiernos Municipales 2025 (muestra inventada)",
    "readme.txt" = "Descripcion de las carpetas del paquete de datos abiertos."
  )
)

# Edicion 2021: rutas con "\" -----------------------------------------------------------
escribir_zip(
  "cngmd2021_alcaldias.zip",
  tablas = list(
    "conjunto_de_datos\\0_indice_cngmd2021.csv" = tabla(
      ARCHIVO = c("m1s2p1", "m1s2p9"),
      CONTENIDO = c("Personas titulares de las alcald\u00edas, seg\u00fan sexo, al cierre del a\u00f1o 2020.",
                    "Temas de las sesiones de los concejos, durante el a\u00f1o 2020.")
    ),
    "conjunto_de_datos\\m1s2p1_cngmd2021.csv" = tabla(
      ubicageo_c = c("9002", "9003", "9017"),
      sexo_i = c("2", "1", "2"),
      total = c("1", "NA", "3")
    ),
    "conjunto_de_datos\\m1s2p9_cngmd2021.csv" = tabla(
      tema_i = c("1", "2"),
      sesiones = c("12", "7")
    ),
    "catalogos\\sexo_i.csv" = sexo
  ),
  otros = list(
    "diccionario_de_datos\\readme.txt" = "NSS: No cuenta con elementos para responder",
    "metadatos\\metadatos_cngmd_2021.txt" = "Muestra inventada"
  )
)

# Edicion 2019: carpeta con espacio y sin catalogos -------------------------------------
escribir_zip(
  "cngmd2019_actividad.zip",
  tablas = list(
    "conjunto_de datos/cabildos_cngmd2019.csv" = tabla(
      ubic_geo = c("01001", "06002"),
      sesiones = c("24", "18")
    ),
    "conjunto_de datos/iniciati_cngmd2019.csv" = tabla(
      ubic_geo = c("01001", "06002"),
      iniciati = c("5", "0")
    )
  ),
  otros = list("metadatos/metadatos_cngmd_2019.txt" = "Muestra inventada")
)

# Edicion 2015: carpeta de datos dentro de otra --------------------------------------------
escribir_zip(
  "cngmd2015_estructura.zip",
  tablas = list(
    "Estruct_aytto_cngmd2015_dbf/conjunto_de_datos/ayuntami.csv" = tabla(
      ubic_geo = c("01001", "06002", "14039"),
      entidad = c("1", "6", "14"),
      sindicos = c("2", "1", "3"),
      regidor = c("14", "11", "19")
    ),
    "Estruct_aytto_cngmd2015_dbf/catalogos/entidad.csv" = tabla(
      entidad = c("1", "6", "14"),
      descrip = c("Aguascalientes", "Colima", "Jalisco")
    ),
    "Estruct_aytto_cngmd2015_dbf/diccionario_de_datos/diccionario_datos_estructura_cngmd2015.csv" = tabla(
      V1 = c("Diccionario de datos", "Tabla: ayuntami"),
      V2 = c("", "S\u00edndicos y regidores del ayuntamiento")
    )
  )
)

# Edicion 2011 en CSV --------------------------------------------------------------------------
comisiones <- function(columna) {
  datos <- tabla(ubic_geo = c("01001", "06002", "14039"), valor = c("3", "5", "8"))
  names(datos)[2] <- columna
  datos
}
escribir_zip(
  "cngmd2011_comisiones.zip",
  tablas = list(
    "conjunto_de_datos/act_ayun.csv" = comisiones("ses_cab"),
    "conjunto_de_datos/com_ayun.csv" = comisiones("comision"),
    "conjunto_de_datos/com_tasu.csv" = comisiones("tema_asu"),
    "conjunto_de_datos/ini_ayun.csv" = comisiones("iniciati"),
    "conjunto_de_datos/in_teasu.csv" = comisiones("tema_asu"),
    "catalogos/ubi_geo.csv" = tabla(
      ubic_geo = c("1001", "6002", "14039"),
      descrip = c("Aguascalientes", "Colima", "Guadalajara")
    )
  ),
  otros = list("metadatos/metadatos_cngmd_2011.txt" = "Muestra inventada")
)

# Edicion 2011 en DBF --------------------------------------------------------------------------
# Los nombres de las tablas y de las columnas son los del archivo del INEGI: en
# el modulo de agua, la clave del municipio se llama foliomn_ap, folio_pres o
# folioagblo (esta, guardada como numero). El texto esta en UTF-8 y trae letras
# con acento danadas de varias maneras, como en el archivo real; reparar_acentos()
# debe dejar "COMISION" con su O acentuada, "LAZARO CARDENAS", "CANADA" con
# enie, "VINEDOS" y las coordenadas con el signo de grado. "TeNEL" (con e
# acentuada minuscula) se repara porque su columna tiene otra palabra danada
# por la misma conversion; "COMITe", en otra columna, no.
escribir_zip(
  "cngmd2011_agua.zip",
  tablas = list(
    "Agua potable y saneamiento/Base de datos/SECC_I_TR_M5_2011.DBF" = data.frame(
      foliomn_ap = c("01001", "06002", "14039"),
      mun_aguaes = c(1L, 1L, 1L),
      tom_unihab = c(250000L, 48000L, 510000L),
      presta_mun = c(1L, 2L, 1L),
      stringsAsFactors = FALSE
    ),
    "Agua potable y saneamiento/Base de datos/SECC_I_TD_M5_2011_ADMN_APS.DBF" = data.frame(
      id_admn_ap = 1:6,
      folio_pres = c("01001", "01001", "06002", "14039", "14039", "14120"),
      pre_nombre = c(
        "COMISI\u00c3\u201cN DE AGUA POTABLE",
        "R\u00d6O L\u00b5ZARO C\u00b5RDENAS",
        "SISTEMA DE AGUA DE LA CA\u2014ADA",
        "POZO VI\u2022EDOS 21\u221e24\u00a510\u00a5\u00a5",
        "BOCA DEL T\u00e9NEL",
        "CONCIENTIZACI\u00d3N"
      ),
      pre_razsoc = c("COMIT\u00e9 DE AGUA", "MUNICIPIO", "MUNICIPIO", "ORGANISMO OPERADOR", "MUNICIPIO", "MUNICIPIO"),
      pre_agua = c(1L, 1L, 1L, 1L, 0L, 1L),
      stringsAsFactors = FALSE
    ),
    "Agua potable y saneamiento/Base de datos/SECC_III_TD_M5_2011_AGUA_BLOQ.DBF" = data.frame(
      folioagblo = c(1001L, 14039L),
      cove_agblo = c(2L, 5L),
      stringsAsFactors = FALSE
    ),
    "Agua potable y saneamiento/Catalogos/CAT_PREST.DBF" = data.frame(
      CLAVE = c(1L, 2L),
      DESCRIP = c("Organismo operador", "Municipio"),
      stringsAsFactors = FALSE
    )
  ),
  otros = list("Agua potable y saneamiento/Descripcion_Archivos/descripcion.txt" = "Muestra inventada"),
  codificacion = "UTF-8"
)

# Agua potable de 2021 y de 2023 ----------------------------------------------------------------
# La clave del municipio se llama "folio" en 2021 y "mnpio" en 2023, y viene sin
# ceros a la izquierda. La tabla admnlocs no tiene clave geografica. La muestra
# de 2021 trae tambien numeros sin parte entera (".5") o con el punto al final,
# las marcas "N/A" y "NO APLICA" y una celda que solo tiene espacios.
escribir_zip(
  "cngmd2021_agua.zip",
  tablas = list(
    "conjunto_de_datos/admncion.csv" = tabla(
      folio = c("1001", "1002", "14039", "14120"),
      totl_tom = c("329552", "14473", "NSS", "510000"),
      tom_mun = c("5", "1350", "N/A", "No aplica"),
      con_ex_p = c("306.26", ".5", "2468.87", "1176000."),
      c_fija_e = c("", "   ", "CUOTA UNICA", "NO APLICA")
    ),
    "conjunto_de_datos/cuotafij.csv" = tabla(
      id_cuota = c("3841", "3842", "3843"),
      folio = c("29058", "29058", "14039"),
      num_toma = c("3", "5", "8")
    ),
    "conjunto_de_datos/admnlocs.csv" = tabla(
      id_local = c("3", "4"),
      id_aps = c("2541", "2541"),
      localid = c("143763", "143764")
    )
  )
)
escribir_zip(
  "cngmd2023_agua.zip",
  tablas = list(
    "conjunto_de_datos/admncion.csv" = tabla(
      mnpio = c("1001", "1002", "14039"),
      totl_tom = c("358382", "14583", "9000")
    ),
    "conjunto_de_datos/cuotafij.csv" = tabla(
      id_cuota = c("1265", "1266"),
      mnpio = c("8011", "14039"),
      num_toma = c("2", "60")
    )
  )
)

# Residuos solidos de 2019 -----------------------------------------------------------------------
# La tabla de sitios de disposicion final escribe los decimales con coma; su
# columna sd_n_in (numero interior) es texto y tiene un valor con coma. En la
# tabla del origen de los residuos, "folio" es el municipio que informa y
# cve_ent, la entidad de donde vienen los residuos.
escribir_zip(
  "cngmd2019_residuos.zip",
  tablas = list(
    "conjunto_de_datos/secc_iii_tr_m6_2019.csv" = tabla(
      folio = c("01001", "06002", "14039"),
      sdf_num = c("1", "1", "2")
    ),
    "conjunto_de_datos/secc_iii_td_m6_2019_sdfn_rsur.csv" = tabla(
      id_sdfn = c("1", "2", "3"),
      folio = c("01001", "06002", "14039"),
      cve_geo = c("01001001DF", "06002001DF", "14039001DF"),
      sd_n_in = c("SN", "29,800", "S/N"),
      latitud = c("21,85", "19,05", "20,69639"),
      longitud = c("-102,29", "-104,31", "-103,35"),
      ctrl_kwh = c("0", "225236,74", "24000"),
      vida_uti = c("25", "3,5", "30")
    ),
    "conjunto_de_datos/secc_iii_td_m6_2019_orgn_rsur.csv" = tabla(
      id_orgn = c("1", "2", "3"),
      id_sdfn = c("1", "1", "3"),
      folio = c("01001", "01001", "14039"),
      can_kg = c("55000", "15000", "800"),
      cve_ent = c("01", "32", "14"),
      cve_mun = c("01003", "32010", "14039")
    )
  ),
  otros = list(
    # En los modulos de agua y de residuos de 2019, la celda dice "Tabla" y no
    # siempre es la primera de su renglon
    "diccionario_de_datos/diccionario_datos_secc_iii.csv" = c(
      ",\"Tabla: secc_iii_td_m6_2019_orgn_rsur (Origen de los residuos)\",,,",
      "Mnem\u00f3nico (Nombre),Tipo,Longitud,Decimales,Etiqueta o descripci\u00f3n",
      "folio,Car\u00e1cter,5,,Folio",
      "\"Tabla: secc_iii_td_m6_2019_sdfn_rsur (Sitios de disposici\u00f3n final)\",,,,",
      "folio,Car\u00e1cter,5,,Folio",
      "Tabla: secc_iii_tr_m6_2019 (Principal),,,,"
    )
  )
)

# Recursos de las administraciones publicas municipales de 2013 ------------------------------------
# La tabla rec_huma trae las mismas personas dos veces: por sexo (pregunta 2050) y
# por sexo y regimen de contratacion (2060). En Jalisco solo esta la primera. El
# diccionario es un reporte de las tablas del tema y no describe rec_mate.
reporte <- tempfile(fileext = ".csv")
conexion <- file(reporte, open = "wb")
writeBin(iconv(paste0(c(
  "\"Censo Nacional de \nGobiernos Municipales y Delegacionales 2013\nTema: Recursos\",,,,,,",
  paste0(
    "\"Archivo: REC_HUMA.dbf  (Contiene variables que caracterizan a los municipios de acuerdo con el personal de las ",
    "administraciones p\u00fablicas municipales, seg\u00fan sexo y r\u00e9gimen de contrataci\u00f3n, al cierre del a\u00f1o 2012 ",
    "(muestra inventada).)\",,,,,,"
  ),
  "\"N\u00fam.de \ncampo\",Nombre de la columna,Descripci\u00f3n,Tipo de dato,Longitud,C\u00f3digos v\u00e1lidos en la columna,",
  "1,UBIC_GEO,\"Clasificaci\u00f3n de las entidades federativas, y de \u00e9stas a sus municipios\",Car\u00e1cter,5,,",
  "2,SEXO,Clasificaci\u00f3n del personal seg\u00fan sexo,Num\u00e9rico,1,1,Hombres",
  ",,,,,2,Mujeres",
  "\"Archivo: SIS_OPER (Contiene los sistemas operativos.)\",,,,,,"
), "\n", collapse = ""), from = "UTF-8", to = "CP1252", toRaw = TRUE)[[1]], conexion)
close(conexion)
escribir_zip(
  "cngmd2013_recursos.zip",
  tablas = list(
    "conjunto_de_datos/rec_huma.csv" = tabla(
      ubic_geo = c("01001", "01001", "06002", "06002", "14039", "14039", "01001", "01001", "01001", "01001", "06002", "06002"),
      sexo = c("1", "2", "1", "2", "1", "2", "1", "1", "2", "2", "1", "2"),
      reg_cont = c("", "", "", "", "", "", "1", "2", "1", "2", "1", "1"),
      estructu = c(rep("2050", 6), rep("2060", 6)),
      tt_perso = c("30", "20", "7", "9", "4", "6", "10", "20", "15", "5", "7", "9")
    ),
    "conjunto_de_datos/rec_mate.csv" = tabla(
      ubic_geo = c("01001", "06002", "01001", "06002"), estructu = c("3010", "3010", "3020", "3020"),
      bi_inmue = c("12", "3", "", ""), vehiculo = c("", "", "40", "8")
    ),
    "conjunto_de_datos/sis_oper.csv" = tabla(ubic_geo = c("01001", "06002"), sist_ope = c("1", "2"), estructu = "3030"),
    "catalogos/sexo.csv" = tabla(sexo = c("1", "2"), descrip = c("Hombres", "Mujeres")),
    "catalogos/estructu.csv" = tabla(
      estructu = c("2050", "2060", "3010", "3020", "3030"),
      descrip = c("Personal, seg\u00fan sexo", "Personal, seg\u00fan sexo y r\u00e9gimen de contrataci\u00f3n", "Bienes inmuebles",
                  "Parque vehicular", "Sistemas operativos")
    )
  ),
  binarios = c("diccionario_de_datos/diccionario_de_datos_recursos_cngmd2013.csv" = reporte)
)

# CNGMD 2021: una tabla con su bitacora de cambios, que no es una tabla del tema
# (tests/testthat/test-cndhf.R). La prueba armaba este zip con utils::zip(), que
# necesita el programa externo zip (H-36).
escribir_zip(
  "cngmd2021_bitacora.zip",
  list(),
  otros = list(
    "conjunto_de_datos/m1s1p1_cngmd2021.csv" = c("cvegeo,dato", "01001,1"),
    "conjunto_de_datos/m1s1p1_cngmd2021_bitacora_de_cambios.csv" = c("cvegeo,dato", "01001,1")
  )
)

# Actividades estadisticas y geograficas de 2015 ---------------------------------------------------
# Las dos copias de cada fila, mezcladas
estadistica <- tabla(
  ubic_geo = c("1001", "01001", "14039", "31050"), ins_estg = c("2", "", "1", "2"), tipo_inf = c("", "1", "", ""),
  estructu = c("213000", "213100", "213000", "213000"), tt_perin = c("", "4", "12", "")
)
raiz <- "act_estadis_geograficas_cngmd2015_dbf/"
escribir_zip(
  "cngmd2015_estadistica.zip",
  tablas = stats::setNames(
    list(
      estadistica[c(3, 1, 2, 3, 4, 2, 1, 4), ],
      tabla(estructu = c("213000", "213100"), descrip = c("Existencia de un \u00e1rea", "Personal del \u00e1rea")),
      tabla(ubic_geo = c("01001", "14039"), descrip = c("Aguascalientes", "Guadalajara"))
    ),
    paste0(raiz, c("conjunto_de_datos/esta_geo.csv", "catalogo/estructu.csv", "catalogo/ubic_geo.csv"))
  ),
  otros = stats::setNames(list("Muestra inventada"), paste0(raiz, "metadatos/metadatos_cngmd_2015.txt"))
)

# Puestas a disposicion de 2021 --------------------------------------------------------------------
# El delito 20600 es la suma de 20601, 20602 y 20699, y la falta 10300, la de 10301 y 10302.
# m3s2p10 no trae ni delitos ni faltas
delitos <- c("10100", "20600", "20601", "20602", "20699", "99999")
faltas <- c("10100", "10300", "10301", "10302", "19999")
escribir_zip(
  "cngmd2021_disposicion.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_cngmd2021.csv" = tabla(
      ARCHIVO = c("m3s2p10", "m3s2p11", "m3s2p13"),
      CONTENIDO = c("Puestas a disposici\u00f3n.", "Presuntas faltas c\u00edvicas, seg\u00fan tipo.", "Presuntos delitos, seg\u00fan tipo.")
    ),
    "conjunto_de_datos/m3s2p10_cngmd2021.csv" = tabla(ubicageo_c = c("1001", "14039"), totalca1 = c("300", "NSS")),
    "conjunto_de_datos/m3s2p11_cngmd2021.csv" = tabla(
      ubicageo_c = rep(c("1001", "14039"), each = 5), contrave_b = "1", faltcivi_c = rep(faltas, 2),
      infsextt = c("19", "8", "3", "5", "2", "40", "NSS", "NSS", "NSS", "0"),
      infsexs1 = c("17", "8", "3", "5", "1", "35", "NSS", "NSS", "NSS", "0")
    ),
    "conjunto_de_datos/m3s2p13_cngmd2021.csv" = tabla(
      ubicageo_c = rep(c("1001", "14039"), each = 6), bienjuri_b = rep(c("1", "2", "2", "2", "2", "9"), 2),
      tipdelit_e = rep(delitos, 2), totalca1 = c("24", "6", "3", "2", "1", "10", "90", "4", "0", "4", "0", "7")
    ),
    "catalogos/faltcivi_c_cngmd2021.csv" = tabla(faltcivi_c = faltas, descrip = paste("Falta c\u00edvica", 1:5))
  )
)

message("Muestras escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
