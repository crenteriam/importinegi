# Genera los archivos de muestra con los que se prueba cngspspe() sin conexion
# (tests/testthat/fixtures/cngspspe).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cngspspe.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional de
# Gobierno, Seguridad Pública y Sistema Penitenciario Estatales (CNGSPSPE), que se revisó
# el 28 de diciembre de 2026 en los 828 zip del INEGI. Los nombres de los archivos, de
# las tablas y de las columnas son los del INEGI. Algunas tablas del censo traen nombres
# de personas servidoras públicas: aquí no hay ninguno real. Cada muestra reproduce una
# de las formas que la función debe leer:
#
#   cngspspe2020_recursos        Edición 2020: una fila por institución (numeral), con
#                                índice y diccionario en forma de tabla.
#   cngspspe2020_delitos         Edición 2020: una lista de municipios partida en dos
#                                tablas (m2p68 y m2p68a), por delito. Algunos delitos
#                                vienen con su total y con su desglose.
#   cngspspe2020_mando           Edición 2020: la lista partida que no trae la fila
#                                "Resto de los municipios" (m2p103 y m2p103a).
#   cngspspe2019_ambiente        Edición 2019, medio ambiente: nombres de columnas con el
#                                tipo de dato, una columna sin nombre y texto dañado.
#   cngspspe2019_adolescentes    Edición 2019: tratasex viene sin filas en los datos
#                                abiertos; con sus microdatos (_dbf).
#   cngspspe2018_movilidad       Edición 2018, territorio: cada fila viene dos veces,
#                                salvo en una tabla.
#   cngspspe2018_estructura      Edición 2018: datoinst solo está en los microdatos (_dbf).
#   cngspspe2017_ambiente        Edición 2017, medio ambiente: el zip que el INEGI lista
#                                entre los DBF, con las tablas y los catálogos en CSV.
#   cngspspe2017_delitos         Edición 2017: una lista partida cuya columna del delito
#                                se llama distinto en cada parte, con una fila "Resto" sin
#                                desglose y un municipio que está en las dos partes.
#   cngspspe2016_ambiente        Edición 2016, medio ambiente: un solo tema, con las
#                                tablas en una carpeta por sección del cuestionario.
#   cngspspe2015_transparencia   Edición 2015: el catálogo de los temas es el de otro
#                                tema; el correcto está en los microdatos (_dbf).
#   cngspspe2014_infraestructura Edición 2014: cada fila de spinfrae viene dos veces, sin
#                                orden, y la tabla reúne varias preguntas.
#   cngspspe2012_ejercicio       Edición 2012: los nombres de dos columnas de ejer_fnc
#                                están intercambiados. car_gdel no trae la entidad.
#   cngspspe2011_recursos        Edición 2011: ubic_geo es la clave de la entidad, y cada
#                                tabla llama de otra forma a la columna que dice a qué
#                                pregunta pertenece cada fila.
#
# Las entradas con "\" se guardan así solo si el script corre en Linux o
# macOS: en Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cngspspe")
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
# Entradas de un tema. `raiz` es la carpeta en la que vienen todas las demás hasta 2017, y
# `siglas`, el final del nombre de cada archivo, desde 2018. `diccionario` son las líneas
# del diccionario de las ediciones anteriores a 2020, que es un documento
entradas <- function(datos, catalogos, raiz = "", siglas = "", diccionario = NULL, separador = "/") {
  archivos <- function(carpeta, tablas) {
    lapply(names(tablas), function(nombre) {
      entrada(paste0(raiz, carpeta, separador, nombre, siglas, ".csv"), tablas[[nombre]])
    })
  }
  c(
    list(entrada(paste0(raiz, "metadatos", separador), raw())),
    archivos("catalogos", catalogos),
    archivos("conjunto_de_datos", datos),
    if (!is.null(diccionario)) {
      list(entrada(paste0(raiz, "diccionario_de_datos", separador, "diccionario_de_datos_tema", siglas, ".csv"), diccionario))
    },
    list(entrada(paste0(raiz, "metadatos", separador, "metadatos_cngspspe.txt"), "Muestra inventada"))
  )
}
# Las del diccionario de la edición 2020, una tabla por cada tabla de datos
diccionarios_2020 <- function(columnas) {
  lapply(names(columnas), function(nombre) {
    entrada(paste0("diccionario_de_datos/diccionario_de_datos_", nombre, "_cngspspe2020.csv"), tabla(
      COLUMNA = columnas[[nombre]], DESCRIPCION = paste("Variable", columnas[[nombre]]), TIPO_DATO = "Num\u00e9rico",
      LONGITUD = "15", CODIGO_VALIDO = "0-999999999999999, NA, NSS"
    ))
  })
}
indice <- function(...) {
  textos <- c(...)
  tabla(ARCHIVO = names(textos), CONTENIDO = unname(textos))
}

# Cuatro entidades: su clave sin ceros a la izquierda, con ellos y su nombre
clave <- c("1", "9", "14", "31")
clave2 <- c("01", "09", "14", "31")
nombre <- c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Yucat\u00e1n")
entidad <- tabla(entidad = clave2, descrip = nombre)
entidad_a <- tabla(entidad_a = clave, descrip = nombre)

# Edición 2020: recursos humanos -------------------------------------------------------
personal <- tabla(
  entidad_a = rep(clave, each = 2), numeral = rep(c("1", "2"), 4), nombre1 = paste("INSTITUCI\u00d3N INVENTADA", 1:8),
  sexostt = c("120", "300", "NSS", "450", "510", "80", "60", "200"), sexos1 = c("50", "160", "NSS", "200", "250", "30", "20", "90"),
  sexos2 = c("70", "140", "NSS", "250", "260", "50", "40", "110"), clasadmi_a = rep(c("1", "2"), 4)
)
titulares <- tabla(entidad_a = rep(clave, each = 2), numeral = rep(c("1", "2"), 4), sexo_a = c("1", "2", "2", "1", "2", "2", "1", "9"))
escribir_zip_crudo("cngspspe2020_recursos.zip", c(
  entradas(
    datos = list(
      "0_indice" = indice(
        m1s1p2 = "Titulares de las instituciones de la Administraci\u00f3n P\u00fablica, seg\u00fan caracter\u00edsticas, al cierre del a\u00f1o 2019.",
        m1s1p9 = "Personal de las instituciones de la Administraci\u00f3n P\u00fablica, seg\u00fan instituci\u00f3n y sexo, al cierre del a\u00f1o 2019."
      ),
      m1s1p9 = personal, m1s1p2 = titulares
    ),
    catalogos = list(
      entidad_a = entidad_a,
      clasadmi_a = tabla(clasadmi_a = c("1", "2"), descrip = c("Administraci\u00f3n P\u00fablica Centralizada", "Administraci\u00f3n P\u00fablica Paraestatal")),
      sexo_a = tabla(sexo_a = c("0", "1", "2", "9"), descrip = c("No aplica", "Hombre", "Mujer", "No identificado"))
    ),
    siglas = "_cngspspe2020"
  ),
  diccionarios_2020(list(m1s1p2 = names(titulares), m1s1p9 = names(personal)))
))

# Edición 2020: presuntos delitos ------------------------------------------------------
# Aguascalientes solo está en la tabla principal. En Coahuila, la fila "Resto" (5998) es la
# suma de los dos municipios de la segunda tabla. 20600 es la suma de 20601, 20602 y 20699
delitos <- c("10100", "20600", "20601", "20602", "20699", "99999")
por_delito <- function(entidad, municipio, valores) {
  tabla(entidad_a = entidad, tipdelit_b = delitos, ubicageo_b = municipio, totalca1 = as.character(valores))
}
m2p68 <- rbind(
  por_delito("1", "1001", c(12, 6, 3, 2, 1, 40)), por_delito("1", "1002", rep(0, 6)), por_delito("1", "1997", rep(0, 6)),
  por_delito("5", "5002", c(7, 1, 0, 0, 1, 3)), por_delito("5", "5998", c(9, 5, 2, 3, 0, 11)), por_delito("5", "5997", c(0, 0, 0, 0, 0, 2)),
  por_delito("20", "20067", rep("NSS", 6))
)
m2p68a <- rbind(
  por_delito("5", "5001", c(4, 5, 2, 3, 0, 10)), por_delito("5", "5003", c(5, 0, 0, 0, 0, 1)), por_delito("5", "5998", rep("", 6)),
  por_delito("5", "5997", rep(0, 6))
)
escribir_zip_crudo("cngspspe2020_delitos.zip", c(
  entradas(
    datos = list(
      "0_indice" = indice(
        m2prin8 = "Presuntos delitos del fuero com\u00fan y del fuero federal registrados en las intervenciones policiales realizadas, durante el a\u00f1o 2019.",
        m2p68 = "Presuntos delitos del fuero com\u00fan registrados en las intervenciones policiales realizadas, seg\u00fan tipo y ubicaci\u00f3n geogr\u00e1fica de ocurrencia, durante el a\u00f1o 2019.",
        m2p68a = "Presuntos delitos del fuero com\u00fan registrados en las intervenciones policiales realizadas, seg\u00fan tipo y ubicaci\u00f3n geogr\u00e1fica de ocurrencia, durante el a\u00f1o 2019."
      ),
      m2prin8 = tabla(entidad_a = c("1", "5", "20"), totalca1 = c("58", "38", "NSS"), totalca2 = c("6", "4", "NSS")),
      m2p68 = m2p68, m2p68a = m2p68a
    ),
    catalogos = list(
      entidad_a = tabla(entidad_a = c("1", "5", "20"), descrip = c("Aguascalientes", "Coahuila de Zaragoza", "Oaxaca")),
      tipdelit_b = tabla(
        tipdelit_b = delitos,
        descrip = c("Homicidio", "Secuestro", "Secuestro extorsivo", "Secuestro expr\u00e9s", "No especificado", "No especificado")
      ),
      ubicageo_b = tabla(
        ubicageo_b = c("1001", "5001", "5998"), entidad = c("01", "05", "05"), descenti = c("Aguascalientes", "Coahuila de Zaragoza", "Coahuila de Zaragoza"),
        municipi = c("01001", "05001", "05998"), descmpio = c("Aguascalientes", "Abasolo", "Resto de los municipios")
      )
    ),
    siglas = "_cngspspe2020"
  ),
  diccionarios_2020(list(m2prin8 = c("entidad_a", "totalca1", "totalca2"), m2p68 = names(m2p68), m2p68a = names(m2p68a)))
))

# Edición 2020: convenios de Mando Único -----------------------------------------------
convenios <- function(entidad, municipio, valores) {
  tabla(entidad_a = entidad, ubicageo_b = municipio, rensnn1 = "1", autorman_a = "2", totalca1 = valores)
}
escribir_zip_crudo("cngspspe2020_mando.zip", entradas(
  datos = list(
    "0_indice" = indice(
      m2p97 = "Existencia de convenios de Mando \u00danico Policial, durante el a\u00f1o 2019.",
      m2p103 = "Municipios con convenio de Mando \u00danico Policial, durante el a\u00f1o 2019.",
      m2p103a = "Municipios con convenio de Mando \u00danico Policial, durante el a\u00f1o 2019."
    ),
    m2p97 = tabla(entidad_a = c("1", "5"), rensnn1 = c("1", "1")),
    m2p103 = rbind(convenios("1", c("1001", "1002"), c("779", "17")), convenios("5", "5002", "30")),
    m2p103a = convenios("5", c("5001", "5003", "5004"), c("19", "NSS", "56"))
  ),
  catalogos = list(entidad_a = tabla(entidad_a = c("1", "5"), descrip = c("Aguascalientes", "Coahuila de Zaragoza"))),
  siglas = "_cngspspe2020"
))

# Edición 2019: medio ambiente ---------------------------------------------------------
# Texto en UTF-8 leído con la página 850 ("Ó" es "├ô"), y con caracteres de uso privado
con_850 <- function(texto) gsub("\u00d3", "\u251c\u00f4", gsub("\u00c1", "\u251c\u00fc", texto))
escribir_zip_crudo("cngspspe2019_ambiente.zip", entradas(
  datos = list(
    tr_spe19m4_p3_1_a_16_1 = c(
      "\"idp2_5_101,N,19,0\",\"entidad_ma,C,254\",\"num_progra,N,19,0\",\"nomb_progr,C,254\",\"mnto_recur,C,254\"",
      paste0("1,01,1,", con_850("PROGRAMA DE ADMINISTRACI\u00d3N DEL AGUA"), ",1200"),
      paste0("2,14,1,", con_850("PROTECCI\u00d3N DE \u00c1REAS"), ",NS")
    ),
    tr_spe19m4_p3_a_16_mun_c = c(
      "id_p2_5101,entidad_ma,num_progra,nom_progra,codigo_mun,seccionfin,n_pregciab,",
      "1,1,1,PROGRAMA UNO,1,3,3.1.f,", "2,14,1,PROGRAMA DOS,039,3,3.1.f,"
    ),
    # La tilde de "RÍO" quedó como un carácter de uso privado
    tr_spe19m4_p5_2_1 = c("id_1_02_12,num_genera,espec_otro,ento_otr_f", "1,30,\"R\u00c3\uf18dO INVENTADO\",9", "2,NS,,31")
  ),
  catalogos = list(ttc_entidad = tabla(clave = clave2, descrip = nombre)),
  siglas = "_cngspspe2019",
  diccionario = c(
    "\"Archivo: TR_SPE19M4_P3_1_A_16_1.dbf (Contiene los programas en materia de medio ambiente, durante el a\u00f1o 2018)\",,,,",
    "\"Archivo: TR_SPE19M4_P3_A_16_MUN_C.dbf (Contiene los municipios de esos programas, durante el a\u00f1o 2018)\",,,,"
  )
))

# Edición 2019: adolescentes en tratamiento externo ------------------------------------
adolescentes <- tabla(entidad = c("01", "01", "14", "14"), sexo = c("1", "2", "1", "2"), totalca1 = c("30", "4", "71", "NSS"))
escribir_zip_crudo("cngspspe2019_adolescentes.zip", entradas(
  datos = list(tratasex = "entidad,sexo,totalca1", trataext = adolescentes),
  catalogos = list(entidad = entidad, sexo = tabla(sexo = c("1", "2"), descrip = c("Hombre", "Mujer"))),
  siglas = "_cngspspe2019",
  diccionario = c(
    "\"Archivo: TRATAEXT.dbf (Contiene a los adolescentes en tratamiento externo, al cierre del a\u00f1o 2018)\",,,",
    "\"Archivo: TRATASEX.dbf (Contiene a los adolescentes en tratamiento externo, seg\u00fan sexo, al cierre del a\u00f1o 2018)\",,,"
  )
))
escribir_zip(
  "cngspspe2019_adolescentes_dbf.zip",
  tablas = list(
    "Bases_Datos/TRATASEX.DBF" = tabla(ENTIDAD = c("01", "14", "14"), SEXO = c(1L, 1L, 2L), TOTALCA1 = c("12", "35", "3")),
    "Bases_Datos/TRATAEXT.DBF" = tabla(ENTIDAD = "01", SEXO = 1L, TOTALCA1 = "0"),
    "Catalogos/ENTIDAD.DBF" = tabla(ENTIDAD = clave2, DESCRIP = nombre)
  ),
  otros = list("Descripcion_Archivos/descripcion.txt" = "Muestra inventada")
)

# Edición 2018: movilidad --------------------------------------------------------------
# Cada fila dos veces, una copia debajo de otra. habimovi trae además dos filas iguales que
# sí son dos filas. polimovi está como estaría si el INEGI la corrigiera
dos_veces <- function(datos) rbind(datos, datos)
escribir_zip_crudo("cngspspe2018_movilidad.zip", entradas(
  datos = list(
    movilid = dos_veces(tabla(entidad = clave2, re_snn1 = c("1", "2", "1", "1"), nombre = c("SECRETAR\u00cdA UNO", "NA", "SECRETAR\u00cdA DOS", "INSTITUTO"))),
    habimovi = dos_veces(tabla(entidad = c("01", "01", "14"), apraha = c("1", "1", "3"))),
    polimovi = tabla(entidad = c("01", "01", "14"), pomoim = c("1", "2", "5"))
  ),
  catalogos = list(entidad = entidad, apraha = tabla(apraha = c("1", "3"), descrip = c("Campa\u00f1as", "Talleres"))),
  siglas = "_cngspspe2018",
  # Como en otros temas de 2018, dos descripciones no van entre comillas y traen comas, y
  # unas comillas sin cerrar juntan en una celda los renglones que siguen
  diccionario = c(
    "\"Archivo: MOVILID.dbf (Contiene variables que caracterizan a la Entidad Federativa en materia de movilidad, al cierre del a\u00f1o 2017)\",,,",
    "\"Censo Nacional de Gobierno 2018", "Tema: Movilidad\"",
    "Archivo: POLIMOVI.dbf (Contiene las pol\u00edticas de movilidad, al cierre del a\u00f1o 2017)",
    "1,POMOIM,Pol\u00edticas,Num\u00e9rico,2,,No se sabe,\"1, NA, NSS, ND,",
    "\"Censo Nacional de Gobierno 2018", "Tema: Movilidad\"",
    "Archivo: HABIMOVI.dbf (Contiene los h\u00e1bitos de movilidad, seg\u00fan tipo)", "1,APRAHA,H\u00e1bitos,Num\u00e9rico,2,,,"
  )
))

# Edición 2018: estructura organizacional ----------------------------------------------
escribir_zip_crudo("cngspspe2018_estructura.zip", entradas(
  datos = list(
    percontr = tabla(
      entidad = rep(c("01", "14"), each = 3), reg_cont = rep(c("1", "2", "7"), 2), sexostt = c("90", "10", "100", "200", "NSS", "200"),
      sexos1 = c("40", "5", "45", "80", "NSS", "80"), sexos2 = c("50", "5", "55", "120", "NSS", "120")
    )
  ),
  catalogos = list(entidad = entidad, reg_cont = tabla(reg_cont = c("1", "2", "7"), descrip = c("Confianza", "Base", "Total"))),
  siglas = "_cngspspe2018",
  diccionario = c(
    "\"Archivo: PERCONTR.dbf (Contiene al personal seg\u00fan r\u00e9gimen de contrataci\u00f3n, al cierre del a\u00f1o 2017)\",,,",
    "\"Archivo: DATOINST.dbf (Contiene los datos de las instituciones, al cierre del a\u00f1o 2017)\",,,"
  )
))
escribir_zip(
  "cngspspe2018_estructura_dbf.zip",
  tablas = list(
    "Bases_Datos/DATOINST.DBF" = tabla(ENTIDAD = c("01", "14", "14"), NOMBRE = c("INSTITUCI\u00d3N UNO", "INSTITUCI\u00d3N DOS", "INSTITUCI\u00d3N TRES"),
                                       LATITUD = c("21.88", "20 40 12", "NA"), SEXOSTT = c("120", "NSS", "14")),
    "Bases_Datos/PERCONTR.DBF" = tabla(ENTIDAD = "01", REG_CONT = 1L, SEXOSTT = "90"),
    "Catalogos/ENTIDAD.DBF" = tabla(ENTIDAD = clave2, DESCRIP = nombre)
  ),
  otros = list("Descripcion_Archivos/descripcion.txt" = "Muestra inventada")
)

# Edición 2017: medio ambiente ---------------------------------------------------------
# Los proyectos que no existen vienen como filas vacías
carpeta <- "Medio_amb_cngspspe2017_dbf/"
escribir_zip_crudo("cngspspe2017_ambiente.zip", list(
  entrada(paste0(carpeta, "Bases_Datos/"), raw()),
  entrada(paste0(carpeta, "Bases_Datos/tr_spe17m4_p4.csv"), c(
    "id_p4,entidad,nomb_proy_acc,no_aplica,tema,seccion,n_preg", "1,1,PROYECTO INVENTADO,,2,16,16.1", "2,14,OTRO PROYECTO,Na,3,16,16.1", ",,,,,,"
  )),
  entrada(paste0(carpeta, "Bases_Datos/tr_spe17m4_p2_5_a_38_mun_c.csv"), tabla(
    entidad = c("1", "1", "14"), num_program = "1", nomb_programa_accion = "PROGRAMA INVENTADO", codigo_mun = c("1", "2", "39"), seccion = "3", n_preg = "p2.5"
  )),
  entrada(paste0(carpeta, "Catalogos/tc_entidad.csv"), tabla(entidad = clave2, descrip = nombre)),
  entrada(paste0(carpeta, "Descripcion_Archivos/FD_Em4_2017.pdf"), "Muestra inventada")
))

# Edición 2017: presuntos delitos ------------------------------------------------------
# En Chihuahua, la fila "Resto" de 60102 no tiene desglose. En Oaxaca, el INEGI escribió mal
# la clave de un municipio, y 20244 está en las dos partes
en_2017 <- function(columna, entidad, municipio, delito, valores) {
  datos <- tabla(entidad = entidad, ubic_geo = municipio, delito = delito, totalca1 = valores)
  names(datos)[3] <- columna
  datos
}
escribir_zip_crudo("cngspspe2017_delitos.zip", entradas(
  datos = list(
    delitofc = rbind(
      en_2017("te_delit", "08", rep(c("8019", "8999"), each = 2), c("60101", "60102"), c("50", "20", "9", "7")),
      en_2017("te_delit", "20", rep(c("20067", "20244", "20999"), each = 2), c("60101", "60102"), c("8", "1", "3", "0", "6", "5"))
    ),
    delfccom = rbind(
      en_2017("delitos", "08", rep(c("8001", "8002"), each = 2), c("60101", "60102"), c("4", "", "5", "")),
      en_2017("delitos", "20", rep(c("20001", "20244"), each = 2), c("60101", "60102"), c("2", "1", "4", "4"))
    )
  ),
  catalogos = list(
    entidad = tabla(entidad = c("08", "20"), descrip = c("Chihuahua", "Oaxaca")),
    delitos = tabla(delitos = c("60101", "60102"), descrip = c("Delito uno", "Delito dos"))
  ),
  raiz = "interprInfradelvic_cngspspe2017_csv/",
  diccionario = c(
    "\"Archivo: DELITOFC.dbf (Contiene los presuntos delitos del fuero com\u00fan, seg\u00fan ubicaci\u00f3n geogr\u00e1fica, durante el a\u00f1o 2016)\",,,",
    "\"Archivo: DELFCCOM.dbf (Contiene el complemento de los presuntos delitos del fuero com\u00fan, durante el a\u00f1o 2016)\",,,"
  )
))

# Edición 2016: medio ambiente ---------------------------------------------------------
seccion <- function(numero, nombre, datos) {
  raiz <- paste0("Medio_ambiente_cngspspe2016_csv/Seccion_", numero, "/")
  list(
    entrada(paste0(raiz, "conjunto_de_datos/"), raw()),
    entrada(paste0(raiz, "conjunto_de_datos/", nombre, ".csv"), datos),
    entrada(paste0(raiz, "catalogos/secc_", tolower(numero), "_tc_si_no.csv"), tabla(clave = c("1", "2"), descrip = c("S\u00ed", "No"))),
    entrada(paste0(raiz, "diccionario_de_datos/FD_Modulo_4_CNGSPSPE_2016.xlsx"), "Muestra inventada")
  )
}
escribir_zip_crudo("cngspspe2016_ambiente.zip", c(
  seccion("I", "secc_i_1_01", tabla(entidad = clave2, des_entidad = nombre, p1_1 = c("1", "", "1", "2"))),
  seccion("III", "secc_iii_2_05", tabla(id_spe16m4_1_2_05g = c("1", "2"), entidad = c("01", "31"), p2_5_2 = c("350", "NS"))),
  seccion("XX", "secc_xx_1_01", tabla(entidad = clave2, des_entidad = nombre, p11 = c("1", "1", "2", "9")))
))

# Edición 2015: transparencia ----------------------------------------------------------
escribir_zip_crudo("cngspspe2015_transparencia.zip", entradas(
  datos = list(capa_tra = tabla(
    entidad = c("01", "14", "14"), exi_pfcp = c("1", "1", "1"), temas = c("1", "1", "2"), estructu = c("140301", "140301", "140302"),
    tt_curim = c("3", "8", "2"), tt_serca = c("40", "120", "35")
  )),
  catalogos = list(
    entidad = entidad, temas = tabla(temas = c("1", "2"), descrip = c("Mapas de riesgos", "Alerta temprana")),
    # La columna ESTRUCTU tiene su catálogo con otro nombre
    estruct = tabla(estructu = c("140301", "140302"), descrip = c("Cursos impartidos", "Servidores p\u00fablicos capacitados"))
  ),
  raiz = "transparencia_cngspspe2015/",
  diccionario = "\"Archivo: CAPA_TRA.dbf (Contiene la capacitaci\u00f3n en materia de transparencia, durante el a\u00f1o 2014)\",,,"
))
escribir_zip(
  "cngspspe2015_transparencia_dbf.zip",
  tablas = list(
    "Transparencia/Bases_datos/CAPA_TRA.DBF" = tabla(ENTIDAD = "01", TEMAS = 1L),
    "Transparencia/Catalogos/TEMAS.DBF" = tabla(TEMAS = 1:2, DESCRIP = c("Acceso a la informaci\u00f3n", "Protecci\u00f3n de datos personales"))
  ),
  otros = list("Transparencia/Descripcion_archivos/descripcion.txt" = "Muestra inventada")
)

# Edición 2014: infraestructura para la seguridad pública ------------------------------
# Las dos copias de cada fila, mezcladas. Desde 2013, "14999" es de municipio no
# especificado y "14000" lleva el nombre de la entidad
infraestructura <- tabla(
  ENTIDAD = c("01", "01", "01", "14", "14", "14"), UBIC_GEO = c("", "01001", "01005", "", "14039", "14999"), MEC_ESP = "",
  ESTRUCTU = rep(c("2280", "2282", "2282"), 2), TT_COMAN = c("12", "9", "3", "40", "31", "9"), EST_CAMA = ""
)
escribir_zip_crudo("cngspspe2014_infraestructura.zip", entradas(
  datos = list(spinfrae = infraestructura[c(4, 1, 6, 2, 2, 3, 5, 1, 6, 3, 4, 5), ]),
  catalogos = list(
    ENTIDAD = tabla(ENTIDAD = clave2, DESCRIP = nombre),
    ESTRUCTU = tabla(ESTRUCTU = c("2280", "2282"), DESCRIP = c("Comandancias", "Comandancias, seg\u00fan su ubicaci\u00f3n geogr\u00e1fica"))
  ),
  raiz = "infraestructura_cngspspe2014/",
  diccionario = "\"Archivo: SPINFRAE.dbf (Contiene la infraestructura para la seguridad p\u00fablica, al cierre del a\u00f1o 2013)\",,,"
))

# Edición 2012: ejercicio de la función ------------------------------------------------
# TT_VICTI trae los presuntos delitos (preguntas 207 y 209) y TT_PREDE, las víctimas (210).
# El nombre de un catálogo está en la página de códigos de DOS
escribir_zip_crudo("cngspspe2012_ejercicio.zip", c(
  entradas(
    datos = list(
      car_gdel = tabla(UBIC_GEO = c("01000", "01001", "14039"), DELITOS = c("1603", "1701", "1603"), ESTRUCTU = "208", INT_POLI = c("", "12", "80")),
      ejer_fnc = tabla(
        ENTIDAD = c("01", "14", "01", "14"), "ETP_A\u00d1O" = "", DELITOS = c("201", "201", "", ""), SEXO = c("", "", "1", "2"),
        ESTRUCTU = c("207", "209", "210", "210"), TT_VICTI = c("35", "90", "", ""), TT_PREDE = c("", "", "20", "41"), TT_PROBR = "", check.names = FALSE
      )
    ),
    catalogos = list(ENTIDAD = tabla(ENTIDAD = clave2, DESCRIP = nombre), ESTRUCTU = tabla(
      ESTRUCTU = c("207", "208", "209", "210"),
      DESCRIP = c("Presuntos delitos del fuero com\u00fan", "Presuntos delitos, por municipio", "Presuntos delitos del fuero federal", "V\u00edctimas")
    )),
    raiz = "ejercicio_funcion_cngspspe2012/",
    diccionario = "\"Archivo: EJER_FNC.dbf (Contiene las intervenciones de la polic\u00eda, durante el a\u00f1o 2011)\",,,"
  ),
  list(entrada(bytes_dos("ejercicio_funcion_cngspspe2012/catalogos/etp_a\u00f1o.csv"), c("ETP_A\u00d1O,DESCRIP", "1,Primer trimestre")))
))

# Edición 2011: recursos ---------------------------------------------------------------
escribir_zip_crudo("cngspspe2011_recursos.zip", c(
  list(entrada("metadatos\\", raw())),
  entradas(
    datos = list(
      rec_hum = tabla(
        UBIC_GEO = c("01", "01", "01", "14", "14", "14"), FUNCION = c("", "13", "14", "", "13", "14"), C_TOT_PE = c("1", "4", "4", "1", "4", "4"),
        TOT_PERS = c("", "4", "19", "", "30", "17"), TOT_ENT = c("23", "", "", "47", "", "")
      ),
      rec_mat = tabla(UBIC_GEO = c("01", "01", "14"), CTRL_TOT = c("1", "2", "1"), FUNCION = c("", "13", ""), EST_TEL = c("", "2", ""), TOT_TEL = c("120", "", "300")),
      pro_comp = tabla(UBIC_GEO = c("01", "14"), PR_COMPU = c("1", "3"))
    ),
    catalogos = list(
      ubic_geo = tabla(UBIC_GEO = clave2, DESCRIP = nombre),
      c_tot_pe = tabla(C_TOT_PE = c("1", "4"), DESCRIP = c("Total general por entidad", "Total desglosado especificando el tipo de funci\u00f3n")),
      ctrl_tot = tabla(CTRL_TOT = c("1", "2"), DESCRIP = c("Total general por entidad", "Total desglosado especificando el tipo de funci\u00f3n"))
    ),
    diccionario = c(
      "\"Archivo: REC_HUM.dbf (Contiene al personal de las administraciones p\u00fablicas, al cierre del a\u00f1o 2010.)\",,,",
      "\"Archivo: REC_MAT.dbf (Contiene los bienes de las administraciones p\u00fablicas, al cierre del a\u00f1o 2010.)\",,,"
    )
  )
))

message("Muestras escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
