# Genera los archivos de muestra con los que se prueba cntaippdpe() sin
# conexion (tests/testthat/fixtures/cntaippdpe).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cntaippdpe.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional
# de Transparencia, Acceso a la Información Pública y Protección de Datos
# Personales Estatal (CNTAIPPDPE), que se revisó el 26 de diciembre de 2026 en
# los 186 zip del INEGI. Los nombres de los archivos, de las tablas y de las
# columnas son los del INEGI. Algunas tablas del censo traen nombres, teléfonos y
# correos de los organismos: aquí no hay ninguno real. Cada muestra reproduce una
# de las formas que la función debe leer:
#
#   cntaippdpe2023_medios    Edición 2023: una tabla por pregunta, índice,
#                            diccionario por tabla y "\" como separador de
#                            carpetas. La clave de la entidad viene dos veces:
#                            entidad_a, sin ceros a la izquierda, y enticve1.
#   cntaippdpe2023_recursos  Edición 2023: ubicación de cada organismo, con la
#                            clave del municipio y las coordenadas, su personal y
#                            su presupuesto.
#   cntaippdpe2023_sujetos   Edición 2023: lista de sujetos obligados, con la
#                            clave que les da cada organismo (integra1).
#   cntaippdpe2023_unidades  Edición 2023: otra lista de sujetos obligados, en
#                            otro orden, con esa misma clave.
#   cntaippdpe2020_archivos  Edición 2020: coordenadas con dos puntos en lugar del
#                            punto decimal, y la sigla NA donde no aplican.
#   cntaippdpe2019_recursos  Edición 2019: nombres cortos con las siglas del
#                            censo, un diccionario con forma de reporte y una fila
#                            de total entre las categorías.
#   cntaippdpe2017_sujetos   Edición 2017, que el INEGI lista en la página de la
#                            edición 2016: nombres cortos, la sigla NSS y una
#                            entrada "metadatos\" (con barra invertida).
#   cntaippdpe2016_recursos  Edición 2016: una tabla que reúne varias preguntas del
#                            cuestionario (columna estructu) y repite sus totales.
#                            Las cantidades que faltan vienen vacías, y una columna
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
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cntaippdpe")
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
# Entradas de un tema: las tablas, los catálogos y los diccionarios de cada una, con
# las siglas de la edición en su nombre. `separador` es el de sus carpetas
entradas <- function(edicion, datos, catalogos, diccionarios = list(), indice = NULL, separador = "/") {
  ruta <- function(carpeta, nombre, antes = "") {
    paste0(carpeta, separador, antes, nombre, "_cntaippdpe", edicion, ".csv")
  }
  if (!is.null(indice)) {
    datos[["0_indice"]] <- tabla(ARCHIVO = paste0(names(indice), "_cntaippdpe", edicion), CONTENIDO = unname(indice))
  }
  c(
    lapply(names(datos), function(nombre) entrada(ruta("conjunto_de_datos", nombre), datos[[nombre]])),
    lapply(names(catalogos), function(nombre) entrada(ruta("catalogos", nombre), catalogos[[nombre]])),
    lapply(names(diccionarios), function(nombre) {
      entrada(ruta("diccionario_de_datos", nombre, "diccionario_de_datos_"), diccionarios[[nombre]])
    }),
    list(
      entrada(paste0("metadatos", separador, "metadatos_cntaippdpe_", edicion, ".txt"), "Muestra inventada"),
      entrada("readme.txt", "Muestra inventada")
    )
  )
}
diccionario <- function(columna, descripcion) {
  tabla(COLUMNA = columna, DESCRIPCION = descripcion, ORIGEN = "SECC III. 1", TIPO_DATO = "Num\u00e9rico", LONGITUD = "15",
        CODIGO_VALIDO = "0-999999999999999, NA, NSS, ND, NP, NULL")
}
# Diccionario de las ediciones 2016 a 2019: un reporte de las tablas del tema
reporte <- function(edicion, ...) {
  tablas <- c(...)
  c(
    paste0("\"Censo Nacional de \nTransparencia, Acceso a la Informaci\u00f3n P\u00fablica y Protecci\u00f3n de Datos Personales Estatal ",
           edicion, "\",,,,,,,"),
    unlist(lapply(names(tablas), function(nombre) {
      c(paste0("\"Archivo: ", nombre, ".dbf (", tablas[[nombre]], ")\",,,,,,,"),
        "\"N\u00fam.de \ncampo\",Nombre de la columna,Descripci\u00f3n,Tipo de dato,Longitud,C\u00f3digos v\u00e1lidos en la columna,,",
        "1,ENTIDAD,Clasificaci\u00f3n de las entidades federativas,Car\u00e1cter,2,01,Aguascalientes,")
    }), use.names = FALSE)
  )
}

# Cuatro entidades: su clave sin ceros a la izquierda, con ellos y su nombre
clave <- c("1", "9", "14", "19")
clave2 <- c("01", "09", "14", "19")
nombre <- c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Nuevo Le\u00f3n")
entidad_a <- tabla(entidad_a = c(clave, "99"), descrip = c(nombre, "No especificado"))
entidad <- tabla(entidad = c(clave2, "99"), descrip = c(nombre, "No especificado"))
tipos <- tabla(sujobli_a = c("100", "200"), descrip = c("Poder Ejecutivo", "Municipios"))

# Edición 2023: medios de impugnación ----------------------------------------------------
escribir_zip_crudo("cntaippdpe2023_medios.zip", entradas(
  2023, separador = "\\",
  indice = c(
    m2s3p1 = "Recursos de revisi\u00f3n recibidos por el organismo garante, seg\u00fan materia y tipo de ingreso, durante el a\u00f1o 2022.",
    m2s3p3 = "Sujetos obligados con recursos de revisi\u00f3n, seg\u00fan tipo, durante el a\u00f1o 2022."
  ),
  datos = list(
    # Una fila por entidad y materia
    m2s3p1 = tabla(
      entidad_a = rep(clave, each = 2), enticve1 = rep(clave2, each = 2), materias_v = rep(c("1", "2"), 4),
      tingrett = c("485", "10", "3000", "120", "2100", "40", "900", "15"), tingre1 = c("2", "1", "0", "0", "5", "0", "1", "0")
    ),
    # Con la sigla NSS en una entidad y NA donde el tipo no aplica
    m2s3p3 = tabla(
      entidad_a = rep(clave, each = 2), enticve1 = rep(clave2, each = 2), sujobli_a = rep(c("100", "200"), 4),
      noaplica = c("NA", "1", rep("NA", 6)), totalca1 = c("12", "NA", "30", "16", "25", "40", "NSS", "9")
    )
  ),
  catalogos = list(
    entidad_a = entidad_a, sujobli_a = tipos,
    materias_v = tabla(materias_v = c("0", "1", "2"), descrip = c("No aplica", "Acceso a la informaci\u00f3n p\u00fablica", "Protecci\u00f3n de datos personales"))
  ),
  diccionarios = list(
    m2s3p1 = diccionario(c("entidad_a", "enticve1", "materias_v", "tingrett", "tingre1"),
                         c("Entidad federativa", "Clave de la entidad", "Materia", "Total", "Recibidos en a\u00f1os anteriores")),
    m2s3p3 = diccionario(c("entidad_a", "enticve1", "sujobli_a", "noaplica", "totalca1"),
                         c("Entidad federativa", "Clave de la entidad", "Tipo de sujeto obligado", "No aplica", "Total"))
  )
))

# Edición 2023: estructura organizacional y recursos ------------------------------------------
escribir_zip_crudo("cntaippdpe2023_recursos.zip", entradas(
  2023,
  indice = c(
    m1s3p1cp1 = "Ubicaci\u00f3n del organismo garante, al cierre del a\u00f1o 2022.",
    m1s3p3 = "Personal adscrito al organismo garante, seg\u00fan sexo, al cierre del a\u00f1o 2022.",
    m1s3p16 = "Presupuesto del organismo garante, seg\u00fan tipo, durante el a\u00f1o 2022."
  ),
  datos = list(
    # La clave del municipio llega sin ceros en una entidad, y la longitud con un
    # cero a la izquierda en otra
    m1s3p1cp1 = tabla(
      entidad_a = clave, enticve1 = clave2, nombre1 = paste("ORGANISMO INVENTADO", 1:4), municve1 = c("1", "015", "039", "039"),
      municip1 = c("AGUASCALIENTES", "CUAUHT\u00c9MOC", "GUADALAJARA", "MONTERREY"), latitud1 = c("21.88", "19.43", "20.67", "NO APLICA"),
      longitu1 = c("-102.29", "-099.15", "-103.35", "NO APLICA")
    ),
    m1s3p3 = tabla(
      entidad_a = clave, enticve1 = clave2, sexostt = c("40", "120", "95", "60"), sexos1 = c("18", "50", "45", "28"),
      sexos2 = c("22", "70", "50", "32")
    ),
    m1s3p16 = tabla(
      entidad_a = clave, enticve1 = clave2, presup1 = c("1000", "9000", "7000", "NSS"), presup2 = c("900", "8800", "6900", "5000"),
      presup3 = c("890", "8700", "6800", "4900")
    )
  ),
  catalogos = list(entidad_a = entidad_a),
  diccionarios = list(m1s3p16 = diccionario(c("entidad_a", "presup3"), c("Entidad federativa", "Presupuesto ejercido")))
))

# Edición 2023: listas de sujetos obligados -----------------------------------------------------
# El consecutivo (numeral, identifi) no es el mismo en las dos listas: la segunda
# va en otro orden. La clave integra1 si lo es, pero solo dentro de cada entidad
lista <- tabla(
  entidad_a = c("1", "1", "14", "14", "14"), enticve1 = c("01", "01", "14", "14", "14"), numeral = c("1", "2", "1", "2", "3"),
  nombre1 = c("SECRETAR\u00cdA A", "MUNICIPIO B", "SECRETAR\u00cdA C", "MUNICIPIO D", "MUNICIPIO E"),
  integra1 = c("001", "002", "001", "002", "003"), sujobli_a = c("100", "200", "100", "200", "200")
)
escribir_zip_crudo("cntaippdpe2023_sujetos.zip", entradas(
  2023,
  indice = c(
    m3s1p1a = "Sujetos obligados que reportaban informaci\u00f3n al organismo garante, seg\u00fan tipo, al cierre del a\u00f1o 2022.",
    m3s1p1b = "Sujetos obligados que reportaban informaci\u00f3n al organismo garante, al cierre del a\u00f1o 2022."
  ),
  datos = list(m3s1p1a = lista, m3s1p1b = tabla(entidad_a = c("1", "14"), enticve1 = c("01", "14"), totalca1 = c("2", "3"))),
  catalogos = list(entidad_a = entidad_a, sujobli_a = tipos)
))
escribir_zip_crudo("cntaippdpe2023_unidades.zip", entradas(
  2023,
  indice = c(m3s4p1cp = "Personal adscrito a la unidad de transparencia de los sujetos obligados, al cierre del a\u00f1o 2022."),
  datos = list(m3s4p1cp = tabla(
    entidad_a = lista$entidad_a[c(2, 1, 5, 4, 3)], enticve1 = lista$enticve1[c(2, 1, 5, 4, 3)], identifi = c("1", "2", "1", "2", "3"),
    nombre1 = lista$nombre1[c(2, 1, 5, 4, 3)], integra1 = lista$integra1[c(2, 1, 5, 4, 3)], totalca1 = c("4", "3", "NSS", "6", "8")
  )),
  catalogos = list(entidad_a = entidad_a)
))

# Edición 2020: archivos de cada organismo --------------------------------------------------------
escribir_zip_crudo("cntaippdpe2020_archivos.zip", entradas(
  2020,
  indice = c(m1p107 = "\u00c1reas operativas de archivo, al cierre del a\u00f1o 2019."),
  datos = list(m1p107 = tabla(
    entidad_a = rep(clave, each = 2), areopera_b = rep(c("1", "2"), 4), noaplica = c("NA", "1", "NA", "NA", "NA", "1", "NA", "1"),
    latitud1 = c("21:880000", "NA", "19:430000", "19:440000", "20:670000", "NA", "25:680000", "NA"),
    longitu1 = c("-102:290000", "NA", "-99:150000", "-99:160000", "-103:350000", "NA", "-100:310000", "NA")
  )),
  catalogos = list(entidad_a = entidad_a, areopera_b = tabla(areopera_b = c("0", "1", "2"), descrip = c("No aplica", "Archivo de concentraci\u00f3n", "Archivo hist\u00f3rico"))),
  diccionarios = list(m1p107 = diccionario(c("entidad_a", "latitud1"), c("Entidad federativa", "Latitud")))
))

# Edición 2019: recursos humanos ----------------------------------------------------------------------
# El código 3 de `sexo` es el total de los demás
escribir_zip_crudo("cntaippdpe2019_recursos.zip", c(
  entradas(
    2019,
    datos = list(
      perso_og = tabla(entidad = rep(clave2, each = 4), sexo = rep(c("1", "2", "3", "9"), 4),
                       totalca1 = c("18", "22", "40", "", "50", "70", "120", "", "45", "50", "95", "", "28", "32", "60", "")),
      percapte = tabla(entidad = clave2, mocapaci = "1", totalca1 = c("4", "NSS", "10", "NA"))
    ),
    catalogos = list(entidad = entidad, sexo = tabla(sexo = c("1", "2", "3", "9"), descrip = c("Hombres", "Mujeres", "Total", "No especificado")))
  ),
  list(entrada("diccionario_de_datos/diccionario_datos_recursos_humanos_cntaippdpe2019.csv", reporte(
    2019, PERSO_OG = "Contiene el personal, seg\u00fan sexo, al cierre del a\u00f1o 2018.", PERCAPTE = "Contiene el personal capacitado."
  )))
))

# Edición 2017: sujetos obligados ------------------------------------------------------------------------
escribir_zip_crudo("cntaippdpe2017_sujetos.zip", list(
  entrada("conjunto_de_datos/suje_obl.csv", tabla(
    entidad = c("01", "01", "14"), nom_suje = c("SECRETAR\u00cdA A", "MUNICIPIO B", "SECRETAR\u00cdA C"), su_oblig = c("10", "20", "10")
  )),
  entrada("conjunto_de_datos/ressujob.csv", tabla(
    entidad = rep(clave2, each = 2), su_oblig = rep(c("10", "20"), 4), totalca1 = c("18", "11", "NSS", "16", "30", "125", "22", "51")
  )),
  entrada("catalogos/entidad.csv", entidad),
  entrada("catalogos/su_oblig.csv", tabla(su_oblig = c("10", "20"), descrip = c("Poder Ejecutivo", "Municipios o Delegaciones"))),
  entrada("diccionario_de_datos/diccionario_datos_sujetos_obligado_cntaippdpe2017.csv", reporte(
    2017, RESSUJOB = "Contiene los sujetos obligados, seg\u00fan tipo.", SUJE_OBL = "Contiene la lista de los sujetos obligados."
  )),
  entrada("modelo_entidad_relacion/modelo_er_sujetos_obligado_cntaippdpe2017.png", charToRaw("Muestra inventada")),
  list(nombre = charToRaw("metadatos\\"), contenido = raw())
))

# Edición 2016: recursos humanos ---------------------------------------------------------------------------
# Las 80 personas están dos veces en rec_hum: por sexo (10200800) y por sexo y edad
# (10200900). La tercera pregunta (10201500) no cuenta personas.
por_sexo <- tabla(
  entidad = rep(clave2, each = 2), sexo = rep(c("1", "2"), 4), rangedad = "", exi_area = "", estructu = "10200800",
  tt_perso = c("5", "7", "12", "14", "9", "11", "10", "12"), est_pers = ""
)
por_edad <- tabla(
  entidad = rep(clave2, each = 4), sexo = rep(c("1", "1", "2", "2"), 4), rangedad = rep(c("1", "2"), 8), exi_area = "",
  estructu = "10200900", tt_perso = c("2", "3", "3", "4", "6", "6", "7", "7", "4", "5", "5", "6", "5", "5", "6", "6"), est_pers = ""
)
area <- tabla(entidad = clave2, sexo = "", rangedad = "", exi_area = c("1", "2", "1", "1"), estructu = "10201500", tt_perso = "", est_pers = c("0", "0", "0", "2"))
escribir_zip_crudo("cntaippdpe2016_recursos.zip", list(
  entrada("conjunto_de_datos/rec_hum.csv", rbind(por_sexo, por_edad, area)),
  entrada("conjunto_de_datos/cap_prda.csv", tabla(entidad = clave2, exi_prda = c("1", "1", "2", "1"), estructu = "10201700", tt_perca = c("4", "9", "", ""), est_perc = c("", "", "0", "2"))),
  entrada("catalogos/entidad.csv", tabla(entidad = clave2, descrip = sub("^Ciudad de M\u00e9xico$", "Distrito Federal", nombre))),
  entrada("catalogos/sexo.csv", tabla(sexo = c("0", "1", "2"), descrip = c("No aplica", "Hombres", "Mujeres"))),
  entrada("catalogos/estatus.csv", tabla(
    estatus = c("0", "1", "2"),
    descrip = c("No aplica (NA)", "Informaci\u00f3n no disponible (ND)", "No cuenta con elementos para responder (NS)")
  )),
  entrada("catalogos/estructu.csv", tabla(
    estructu = c("10200800", "10200900", "10201500", "10201700"),
    descrip = c("Personal que ten\u00eda el Organismo Garante, seg\u00fan sexo", "Personal que ten\u00eda el Organismo Garante, seg\u00fan sexo y rango de edad",
                "Existencia de un \u00e1rea de profesionalizaci\u00f3n", "Existencia de un programa de capacitaci\u00f3n")
  )),
  entrada("diccionario_de_datos/diccionario_datos_recursos_humanos_cntaippdpe2016.csv", reporte(
    2016, REC_HUM = "Contiene las caracter\u00edsticas del personal, al cierre del a\u00f1o 2015.", CAP_PRDA = "Contiene la capacitaci\u00f3n en protecci\u00f3n de datos personales."
  )),
  list(nombre = charToRaw("metadatos\\"), contenido = raw())
))

message("Muestras escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
