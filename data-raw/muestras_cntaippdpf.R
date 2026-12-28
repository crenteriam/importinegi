# Genera los archivos de muestra con los que se prueba cntaippdpf() sin
# conexion (tests/testthat/fixtures/cntaippdpf).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cntaippdpf.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional
# de Transparencia, Acceso a la Información Pública y Protección de Datos
# Personales Federal (CNTAIPPDPF), que se revisó el 27 de noviembre de 2026 en
# el índice de los 186 zip del INEGI y en sus diccionarios de datos. De las
# columnas, son las del INEGI las que la función trata de forma especial
# (enticve1, municve1, latitud1, longitu1, id_sujeto_obligado, ramo,
# unidad_responsable, folio_solicitud, folio_solicitud_impugnada) y las de las
# tablas del registro de 2023; las demás son inventadas. El 20 de diciembre de
# 2026 se leyeron completas las 1,319 tablas. Cada muestra reproduce una de las
# formas que la
# función debe leer:
#
#   cntaippdpf2023_archivos  Edición 2023: una tabla por pregunta, índice,
#                            diccionario por tabla, catálogo con el sufijo
#                            _cntaippdpf2023, readme.txt en la raíz y entradas
#                            con "\" y con "/" como separador en el mismo zip.
#                            Tablas con la ubicación de los archivos del
#                            Instituto: claves de entidad y de municipio,
#                            coordenadas y la frase "NO APLICA".
#   cntaippdpf2023_registro  Registro de datos estadísticos de 2023: tablas,
#                            índice, catálogo y diccionarios con las siglas
#                            _rdesotaf_cntaippdpf2023; diccionarios sin la
#                            columna ORIGEN; identificadores con y sin ceros a
#                            la izquierda y folios de 15 dígitos.
#   cntaippdpf2017_denuncias Edición 2017: tabla con nombre corto y sin
#                            sufijo, diccionario con forma de reporte y una
#                            entrada "metadatos\" (con barra invertida).
#   cntaippdpf2016_sujetos   Edición 2016, que el INEGI lista en la página de
#                            la edición 2017: la misma forma que la de 2017.
#   cntaippdpf2016_recursos  Edición 2016: una tabla que reúne varias preguntas
#                            del cuestionario (columna estructu) y repite sus
#                            totales, y otra con una sola pregunta. Las
#                            cantidades que faltan vienen vacías, y una columna
#                            "est_" dice por qué.
#
# Las entradas con "\" se guardan así solo si el script corre en Linux o
# macOS: en Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cntaippdpf")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Líneas de un CSV a partir de una tabla, para escribir_zip_crudo()
lineas_csv <- function(datos) {
  utils::capture.output(utils::write.csv(datos, row.names = FALSE, na = ""))
}
entrada <- function(nombre, contenido) {
  list(nombre = charToRaw(nombre), contenido = if (is.data.frame(contenido)) lineas_csv(contenido) else contenido)
}
cantidad <- "0-999999999999999, NA, NSS, ND, NP, NULL"

# Edición 2023, módulo 1: administración de archivos --------------------------
# El zip se escribe byte por byte para mezclar los dos separadores.
escribir_zip_crudo("cntaippdpf2023_archivos.zip", list(
  entrada("readme.txt", "Muestra inventada"),
  entrada("conjunto_de_datos/0_indice_cntaippdpf2023.csv", tabla(
    ARCHIVO = c("m1s7p1_cntaippdpf2023", "m1s7p3_cntaippdpf2023", "m1s7p3cp3_cntaippdpf2023"),
    CONTENIDO = c(
      "Personal del \u00e1rea coordinadora de archivos del Instituto, al cierre del a\u00f1o 2022.",
      "Archivos del Instituto, seg\u00fan tipo y ubicaci\u00f3n, al cierre del a\u00f1o 2022.",
      "Archivos del Instituto, seg\u00fan ubicaci\u00f3n geogr\u00e1fica, al cierre del a\u00f1o 2022."
    )
  )),
  # Un total, con una sigla que se conserva
  entrada("conjunto_de_datos\\m1s7p1_cntaippdpf2023.csv", tabla(totalca1 = "12", totalca2 = "NP")),
  # Ubicación: la fila que no aplica trae la frase en las columnas de texto y
  # la sigla en las de cantidades
  entrada("conjunto_de_datos/m1s7p3_cntaippdpf2023.csv", tabla(
    tiparch1 = c("1", "2"),
    enticve1 = c("09", "NO APLICA"),
    entifed1 = c("CIUDAD DE M\u00c9XICO", "NO APLICA"),
    municve1 = c("003", "NO APLICA"),
    municip1 = c("COYOAC\u00c1N", "NO APLICA"),
    colonia1 = c("INSURGENTES CUICUILCO", "NO APLICA"),
    latitud1 = c("19.307624", "NO APLICA"),
    longitu1 = c("-099.186492", "NO APLICA"),
    totalca1 = c("3250", "NA")
  )),
  # Las claves llegan sin ceros a la izquierda y la latitud solo tiene números
  entrada("conjunto_de_datos\\m1s7p3cp3_cntaippdpf2023.csv", tabla(
    numeral = c("1", "2"),
    enticve1 = c("9", "15"),
    municve1 = c("3", "104"),
    latitud1 = c("19.307624", "19.5375"),
    longitu1 = c("-99.186492", "-99.2012")
  )),
  entrada("catalogos/tiparch1_cntaippdpf2023.csv", tabla(
    tiparch1 = c("1", "2"), descrip = c("Archivo de concentraci\u00f3n", "Archivo hist\u00f3rico")
  )),
  entrada("diccionario_de_datos\\diccionario_de_datos_m1s7p1_cntaippdpf2023.csv", tabla(
    COLUMNA = c("totalca1", "totalca2"), DESCRIPCION = c("Total de personal", "Personal con capacitaci\u00f3n"),
    ORIGEN = "SECC VII. 1", TIPO_DATO = "Car\u00e1cter", LONGITUD = "20", CODIGO_VALIDO = cantidad
  )),
  entrada("diccionario_de_datos/diccionario_de_datos_m1s7p3_cntaippdpf2023.csv", tabla(
    COLUMNA = c("tiparch1", "enticve1", "latitud1"),
    DESCRIPCION = c("Tipo de archivo", "Clave de la entidad federativa", "Latitud"),
    ORIGEN = "SECC VII. 3", TIPO_DATO = c("Num\u00e9rico", "Car\u00e1cter", "Car\u00e1cter"), LONGITUD = c("2", "2", "12"),
    CODIGO_VALIDO = c("1 al 2", "01-32, NA, NULL", "")
  )),
  entrada("metadatos\\metadatos_cntaippdpf2023.txt", "Muestra inventada"),
  entrada("modelo_entidad_relacion/modelo_er_cntaippdpf2023.png", charToRaw("Muestra inventada"))
))

# Edición 2023: registro de datos estadísticos de los sujetos obligados --------
diccionario_registro <- function(columna, descripcion) {
  tabla(COLUMNA = columna, DESCRIPCION = descripcion, TIPO_DATO = "Car\u00e1cter", LONGITUD = "20", CODIGO_VALIDO = "")
}
escribir_zip(
  "cntaippdpf2023_registro.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_rdesotaf_cntaippdpf2023.csv" = tabla(
      ARCHIVO = c("eds1_so_rdesotaf_cntaippdpf2023", "eds1_3_rdesotaf_cntaippdpf2023", "eds1_8_rdesotaf_cntaippdpf2023"),
      CONTENIDO = c(
        "Sujetos obligados del \u00e1mbito federal que reportaron informaci\u00f3n durante el a\u00f1o 2022.",
        "Sobre cada recurso de revisi\u00f3n recibido y atendido por el Instituto durante el a\u00f1o 2022.",
        "Sobre cada solicitud recibida por los sujetos obligados durante el a\u00f1o 2022."
      )
    ),
    # Las columnas son las del INEGI. El nombre y el tipo del sujeto obligado se
    # repiten en las tablas de recursos de revisión y de solicitudes.
    "conjunto_de_datos/eds1_so_rdesotaf_cntaippdpf2023.csv" = tabla(
      id_sujeto_obligado = c("00004", "00015", "10001", "10002"),
      nombre_sujeto_obligado = c("SECRETAR\u00cdA A", "INSTITUTO B", "SINDICATO C", "FIDEICOMISO D"),
      id_tipo_sujeto_obligado = c("1", "1", "19", "11"),
      nombre_tipo_sujeto_obligado = c("Poder Ejecutivo", "Poder Ejecutivo", "Sindicatos", "Fideicomisos y fondos p\u00fablicos")
    ),
    # El folio impugnado puede tener 13 dígitos, ceros a la izquierda o texto
    "conjunto_de_datos/eds1_3_rdesotaf_cntaippdpf2023.csv" = tabla(
      id_sujeto_obligado = c("00004", "10001", "10001"),
      id_exp_rec_revision = c("RRA 10147/22", "RRA 10149/22", "RRD 10401/22"),
      folio_solicitud_impugnada = c("330026222000037", "0673800012322", "INEXISTENTE"),
      ramo = c("06", "12", "12"),
      unidad_responsable = c("004", "100", "100"),
      nombre_sujeto_obligado = c("SECRETAR\u00cdA A", "SINDICATO C", "SINDICATO C"),
      tipo_sujeto_ob = c("1", "19", "19"),
      fecha_recepcion = c("28/06/22", "03/01/22", "15/11/22"),
      materia = c("1", "2", "1"),
      observaciones = ""
    ),
    # Ningún identificador de esta tabla tiene ceros a la izquierda; un folio
    # tiene 13 dígitos
    "conjunto_de_datos/eds1_8_rdesotaf_cntaippdpf2023.csv" = tabla(
      id_sujeto_obligado = c("10001", "10001", "10002", "10002"),
      folio_solicitud = c("330026222000037", "330026222000038", "330031022000004", "3300310220005"),
      ramo = c("12", "12", "20", "20"),
      unidad_responsable = c("100", "100", "311", "311"),
      nombre_sujeto_obligado = c("SINDICATO C", "SINDICATO C", "FIDEICOMISO D", "FIDEICOMISO D"),
      tipo_sujeto_ob = c("19", "19", "11", "11"),
      materia = c("1", "1", "2", "1"),
      fecha_recepcion = c("28/06/22", "29/06/22", "03/01/22", "04/01/22"),
      medio_recep = c("1", "1", "2", "9"),
      estatus_sol = c("1", "1", "2", "1"),
      observaciones = ""
    ),
    "catalogos/materia_rdesotaf_cntaippdpf2023.csv" = tabla(
      materia = c("0", "1", "2"),
      descrip = c("No aplica", "Acceso a la informaci\u00f3n p\u00fablica", "Protecci\u00f3n de datos personales")
    ),
    "diccionario_de_datos/diccionario_de_datos_eds1_so_rdesotaf_cntaippdpf2023.csv" = diccionario_registro(
      c("id_sujeto_obligado", "nombre_sujeto_obligado", "id_tipo_sujeto_obligado", "nombre_tipo_sujeto_obligado"),
      c("Identificador del sujeto obligado", "Nombre del sujeto obligado", "Tipo de sujeto obligado",
        "Nombre del tipo de sujeto obligado")
    ),
    "diccionario_de_datos/diccionario_de_datos_eds1_8_rdesotaf_cntaippdpf2023.csv" = diccionario_registro(
      c("id_sujeto_obligado", "folio_solicitud"), c("Identificador del sujeto obligado", "Folio de la solicitud")
    )
  ),
  otros = list(
    "readme.txt" = "Muestra inventada",
    "metadatos/metadatos_rdesotaf_cntaippdpf2023.txt" = "Muestra inventada"
  )
)

# Ediciones 2017 y 2016: tablas con nombre corto y diccionario en un reporte ---
reporte <- function(edicion, archivo, columna) {
  c(
    paste0("\"Censo Nacional de Transparencia, Acceso a la Informaci\u00f3n P\u00fablica y Protecci\u00f3n de Datos Personales Federal ",
           edicion, "\",,,,,,,,"),
    paste0("\"Archivo: ", archivo, ".dbf (Muestra inventada)\",,,,,,,,"),
    "N\u00fam.de campo,Nombre de la columna,Origen,Descripcion,Tipo de dato,Longitud,C\u00f3digos v\u00e1lidos en la columna,,",
    paste0("1,", columna, ",SECC I. 1,Muestra inventada,Num\u00e9rico,1,1,S\u00ed,"),
    ",,,,,,2,No,"
  )
}
escribir_zip_crudo("cntaippdpf2017_denuncias.zip", list(
  entrada("conjunto_de_datos/den_acom.csv", tabla(
    tip_denu = c("1", "2", "3"), totalden = c("14", "NSS", "0"), observa = c("Ninguna", " ", "NO APLICA")
  )),
  entrada("conjunto_de_datos/den_sanc.csv", tabla(tip_sanc = c("1", "2"), totalsan = c("2", "NA"))),
  entrada("catalogos/tip_denu.csv", tabla(
    tip_denu = c("1", "2", "3"), descrip = c("Por actos", "Por omisiones", "No especificado")
  )),
  entrada("diccionario_de_datos/diccionario_de_datos_denuncias.csv", reporte(2017, "DEN_ACOM", "TIP_DENU")),
  entrada("diccionario_de_datos/diccionario_de_datos_denuncias.png", charToRaw("Muestra inventada")),
  entrada("modelo_entidad_relacion/modelo_er_denuncias.png", charToRaw("Muestra inventada")),
  list(nombre = charToRaw("metadatos\\"), contenido = raw())
))
escribir_zip_crudo("cntaippdpf2016_sujetos.zip", list(
  entrada("conjunto_de_datos/sujeobli.csv", tabla(
    nom_suje = c("Secretar\u00eda A", "Instituto B"), sujeoblf = c("1", "1")
  )),
  entrada("catalogos/sujeoblf.csv", tabla(sujeoblf = c("1", "2"), descrip = c("Poder Ejecutivo", "Poder Legislativo"))),
  entrada("diccionario_de_datos/diccionario_de_datos_sujetos.csv", reporte(2016, "SUJEOBLI", "SUJEOBLF")),
  list(nombre = charToRaw("metadatos\\"), contenido = raw())
))

# Recursos humanos de 2016. Las mismas 30 personas están dos veces en rec_hum: por
# sexo (10200800) y por sexo y edad (10200900). La tercera pregunta (10201500) no
# cuenta personas.
escribir_zip_crudo("cntaippdpf2016_recursos.zip", list(
  entrada("conjunto_de_datos/rec_hum.csv", tabla(
    sexo = c("1", "2", "1", "1", "2", "2", ""), rangedad = c("", "", "1", "2", "1", "2", ""),
    exi_area = c("", "", "", "", "", "", "1"), estructu = c(rep("10200800", 2), rep("10200900", 4), "10201500"),
    tt_perso = c("12", "18", "5", "7", "10", "8", ""), est_pers = c("", "", "", "", "", "", "0")
  )),
  entrada("conjunto_de_datos/cap_prda.csv", tabla(
    sexo = c("1", "2"), estructu = "10201700", tt_perca = c("4", ""), est_perc = c("", "2")
  )),
  entrada("catalogos/sexo.csv", tabla(sexo = c("1", "2"), descrip = c("Hombres", "Mujeres"))),
  entrada("catalogos/estructu.csv", tabla(
    estructu = c("10200800", "10200900", "10201500", "10201700"),
    descrip = c("Personal, seg\u00fan sexo", "Personal, seg\u00fan sexo y rango de edad", "Existencia de una unidad",
                "Personal capacitado, seg\u00fan sexo")
  )),
  entrada("catalogos/estatus.csv", tabla(
    estatus = c("0", "1", "2"),
    descrip = c("No aplica (NA)", "Informaci\u00f3n no disponible (ND)", "No cuenta con elementos para responder (NS)")
  )),
  entrada("diccionario_de_datos/diccionario_datos_recursos_humanos_cntaippdpf2016.csv", c(
    reporte(2016, "REC_HUM", "SEXO"), "\"Archivo: CAP_PRDA.dbf (Muestra inventada)\",,,,,,,,"
  )),
  list(nombre = charToRaw("metadatos\\"), contenido = raw())
))

message("Muestras escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
