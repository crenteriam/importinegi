# Genera los archivos de muestra con los que se prueba cnge() sin conexion
# (tests/testthat/fixtures/cnge).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cnge.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional de
# Gobiernos Estatales (CNGE), que se revisó el 28 de diciembre de 2026 en los 408
# zip del INEGI. Los nombres de los archivos, de las tablas y de las columnas son
# los del INEGI. Algunas tablas del censo traen domicilios, teléfonos y correos de
# oficinas y de personas servidoras públicas: aquí no hay ninguno real. Cada muestra
# reproduce una de las formas que la función debe leer:
#
#   cnge2025_recursos       Edición 2025: la clave de la entidad viene en cvegeo y en
#                           cve_ent, y hay una fila por institución (numeral).
#   cnge2025_estructura     Edición 2025: las instituciones, y la lista de inmuebles,
#                           que repite cada uno por cada institución de su entidad. La
#                           columna siaplica dice cuáles lo ocupan.
#   cnge2025_predial        Edición 2025: una pregunta de opción múltiple (siaplica) y
#                           una lista de municipios donde no todas las entidades tienen.
#   cnge2024_alojamientos   Edición 2024: la clave de la entidad viene en entidad_a, sin
#                           ceros a la izquierda, y en enticve1; clave del municipio y
#                           coordenadas, una con un cero a la izquierda.
#   cnge2024_clima          Edición 2024, medio ambiente: nombres cortos, y una tabla
#                           (munclima) que el diccionario llama muclima.
#   cnge2023_otros          Edición 2023: una tabla (prootros) separada con tabuladores,
#                           y tabuladores y saltos de línea al final de algunos nombres.
#   cnge2023_productivo     Edición 2023: una tabla con un guion bajo de más en el nombre
#                           de su archivo (prospmai_cnge_2023).
#   cnge2022_resguardo      Edición 2022: "\" como separador de carpetas, y siaplica con
#                           el código de la opción, 0 o NSS.
#   cnge2022_certificacion  Edición 2022: el catálogo certi_ambi está en el lugar de la
#                           tabla certambi, que falta.
#   cnge2021_justicia       Edición 2021: justicia cívica, solo de la Ciudad de México,
#                           con la clave en entidad_b.
#   cnge2021_atmosfera      Edición 2021: un municipio sin la clave de su entidad.
#   cnge2021_faltas         Edición 2021: faltas cívicas, con el total de una y con su
#                           desglose, y una lista con las mismas claves y respuestas de sí
#                           o no.
#   cnge2021_tramites       Edición 2021: trámites del registro público, con el total de
#                           cada grupo, el de una de sus partes y el desglose de esa parte.
#
# Las entradas con "\" se guardan así solo si el script corre en Linux o
# macOS: en Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cnge")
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
# Entradas de un tema: las tablas, los catálogos y el diccionario de cada una, con las
# siglas de la edición en su nombre. `separador` es el de sus carpetas
entradas <- function(edicion, indice, datos, catalogos, diccionarios = list(), separador = "/") {
  ruta <- function(carpeta, nombre, antes = "") {
    paste0(carpeta, separador, antes, nombre, if (!grepl("_[0-9]{4}$", nombre)) paste0("_cnge", edicion), ".csv")
  }
  datos[["0_indice"]] <- tabla(ARCHIVO = paste0(names(indice), "_cnge", edicion), CONTENIDO = unname(indice))
  c(
    lapply(names(datos), function(nombre) entrada(ruta("conjunto_de_datos", nombre), datos[[nombre]])),
    lapply(names(catalogos), function(nombre) entrada(ruta("catalogos", nombre), catalogos[[nombre]])),
    lapply(names(diccionarios), function(nombre) {
      entrada(ruta("diccionario_de_datos", nombre, "diccionario_de_datos_"), diccionarios[[nombre]])
    }),
    list(
      entrada(paste0("diccionario_de_datos", separador, "readme.txt"), "Muestra inventada"),
      entrada(paste0("metadatos", separador, "metadatos_cnge_", edicion, ".txt"), "Muestra inventada")
    )
  )
}
diccionario <- function(columna, descripcion) {
  tabla(COLUMNA = columna, DESCRIPCION = descripcion, ORIGEN = "SECC I. 1", TIPO_DATO = "Num\u00e9rico", LONGITUD = "15",
        CODIGO_VALIDO = "0-999999999999999, NA, NSS, ND, NP, NULL")
}

# Cuatro entidades: su clave sin ceros a la izquierda, con ellos y su nombre
clave <- c("1", "9", "14", "31")
clave2 <- c("01", "09", "14", "31")
nombre <- c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Yucat\u00e1n")
entidad_a <- tabla(entidad_a = clave, descrip = nombre)
cve_ent <- tabla(cvegeo = c(clave2, "99"), cve_ent = c(clave2, "99"), nom_ent = c(nombre, "No identificado"))
si_no <- c("No aplica", "S\u00ed", "No")

# Edición 2025: recursos humanos -------------------------------------------------------
# Dos instituciones por entidad. `numeral` se repite entre entidades
instituciones <- tabla(
  cvegeo = rep(clave2, each = 2), cve_ent = rep(clave2, each = 2), numeral = rep(c("1", "2"), 4),
  nombre1 = paste("INSTITUCI\u00d3N INVENTADA", 1:8)
)
escribir_zip_crudo("cnge2025_recursos.zip", entradas(
  2025,
  indice = c(
    m1s1p7 = "Personal que ingres\u00f3 a las instituciones de la Administraci\u00f3n P\u00fablica, seg\u00fan sexo, durante el a\u00f1o 2024.",
    m1s1p8 = "Personal adscrito a las instituciones de la Administraci\u00f3n P\u00fablica, seg\u00fan sexo, al cierre el a\u00f1o 2024.",
    m1s1p19 = "Existencia de alguna instituci\u00f3n responsable de la capacitaci\u00f3n del personal, al cierre del a\u00f1o 2024."
  ),
  datos = list(
    # Con la sigla NSS en una institución
    m1s1p8 = cbind(instituciones, tabla(
      sexostt = c("120", "300", "NSS", "450", "510", "80", "60", "200"), sexos1 = c("50", "160", "NSS", "200", "250", "30", "20", "90"),
      sexos2 = c("70", "140", "NSS", "250", "260", "50", "40", "110")
    )),
    m1s1p7 = cbind(instituciones, tabla(
      sexostt = c("12", "30", "38", "45", "51", "8", "6", "20"), sexos1 = c("5", "16", "18", "20", "25", "3", "2", "9"),
      sexos2 = c("7", "14", "20", "25", "26", "5", "4", "11")
    )),
    m1s1p19 = tabla(
      cvegeo = clave2, cve_ent = clave2, rnspni1 = c("1", "1", "2", "1"), nombre1 = c("DIRECCI\u00d3N INVENTADA", "NO APLICA", "NO APLICA", "NO APLICA")
    )
  ),
  catalogos = list(cve_ent = cve_ent, rnspni1 = tabla(rnspni1 = c("0", "1", "2"), descrip = si_no)),
  diccionarios = list(
    m1s1p8 = diccionario(names(instituciones), c("Clave geoestad\u00edstica concatenada", "Clave del AGEE", "Identificador", "Nombre")),
    m1s1p7 = diccionario(c("cvegeo", "sexostt"), c("Clave geoestad\u00edstica concatenada", "Total"))
  )
))

# Edición 2025: estructura organizacional e infraestructura ----------------------------
# Cada inmueble se repite por cada institución de su entidad, más una fila (0) que las
# reúne a todas. El primero lo ocupan las dos; el segundo y el tercero, una. En el
# cuarto, la entidad no sabe qué instituciones lo ocupan
inmuebles <- tabla(
  entidad = c("01", "01", "14", "31"), refere_a = c("1", "2", "1", "1"), nombre1 = paste("INMUEBLE INVENTADO", 1:4),
  posesion_f = c("1", "2", "1", "1"), municve1 = c("001", "005", "039", "050"),
  municip1 = c("AGUASCALIENTES", "JES\u00daS MAR\u00cdA", "GUADALAJARA", "M\u00c9RIDA"), colonia1 = "COLONIA INVENTADA",
  latitud1 = c("21.880000", "21.960000", "20.670000", "20.970000"), longitu1 = c("-102.290000", "-102.340000", "-103.350000", "-89.620000")
)
cruce <- inmuebles[c(rep(1:3, each = 3), 4), ]
cruce$refere_b <- c(rep(c("0", "1", "2"), 3), "NSS")
cruce$nombre2 <- c(rep(c("TODAS LAS INSTITUCIONES", "INSTITUCI\u00d3N UNO", "INSTITUCI\u00d3N DOS"), 3), "NO IDENTIFICADO")
cruce$siaplica <- c("", "1", "1", "", "1", "", "", "", "1", "NSS")
escribir_zip_crudo("cnge2025_estructura.zip", entradas(
  2025,
  indice = c(
    m1s1p1a = "Instituciones que conformaban la estructura org\u00e1nica de la Administraci\u00f3n P\u00fablica, seg\u00fan clasificaci\u00f3n administrativa, al cierre del a\u00f1o 2024.",
    m1s1p2cp1 = "Bienes inmuebles de la Administraci\u00f3n P\u00fablica, seg\u00fan ubicaci\u00f3n geogr\u00e1fica e instituciones que albergaron, al cierre del a\u00f1o 2024."
  ),
  datos = list(
    m1s1p1a = cbind(instituciones, tabla(clasadmi_a = rep(c("1", "2"), 4))),
    m1s1p2cp1 = cbind(tabla(cvegeo = cruce$entidad, cve_ent = cruce$entidad, numeral = as.character(seq_len(10))),
                      cruce[setdiff(names(cruce), "entidad")])
  ),
  catalogos = list(
    cve_ent = cve_ent,
    clasadmi_a = tabla(clasadmi_a = c("1", "2"), descrip = c("Administraci\u00f3n P\u00fablica Centralizada", "Administraci\u00f3n P\u00fablica Paraestatal")),
    posesion_f = tabla(posesion_f = c("0", "1", "2"), descrip = c("No aplica", "Propios, de la entidad federativa", "Rentados"))
  )
))

# Edición 2025: impuesto predial -------------------------------------------------------
# Tres opciones por entidad. En Jalisco aplican dos
escribir_zip_crudo("cnge2025_predial.zip", entradas(
  2025,
  indice = c(
    m7s1p89 = "Autoridades que realizaron el cobro del impuesto predial en su entidad federativa, durante el a\u00f1o 2024.",
    m7s1p91cp10 = "Municipios/demarcaciones territoriales en los que la administraci\u00f3n estatal realiz\u00f3 el cobro del impuesto predial, durante el a\u00f1o 2024."
  ),
  datos = list(
    m7s1p89 = tabla(
      cvegeo = rep(clave2, each = 3), cve_ent = rep(clave2, each = 3), cobroimp_b = rep(c("1", "2", "9"), 4),
      siaplica = c("NA", "1", "NA", "1", "NA", "NA", "1", "1", "NA", "NA", "1", "NA")
    ),
    m7s1p91cp10 = tabla(
      cvegeo = c("01", "09", "14", "14", "31"), cve_ent = c("01", "09", "14", "14", "31"),
      municve1 = c("NO APLICA", "015", "1", "039", "NO APLICA"),
      municip1 = c("NO APLICA", "CUAUHT\u00c9MOC", "ACATIC", "GUADALAJARA", "NO APLICA")
    )
  ),
  catalogos = list(
    cve_ent = cve_ent,
    cobroimp_b = tabla(cobroimp_b = c("1", "2", "9"), descrip = c("El gobierno estatal", "El gobierno municipal/alcald\u00eda", "No se sabe"))
  )
))

# Edición 2024: alojamientos de asistencia social --------------------------------------
escribir_zip_crudo("cnge2024_alojamientos.zip", entradas(
  2024,
  indice = c(m1s11p3 = "Alojamientos de asistencia social, seg\u00fan ubicaci\u00f3n geogr\u00e1fica, al cierre del a\u00f1o 2023."),
  datos = list(m1s11p3 = tabla(
    entidad_a = clave, enticve1 = clave2, numeral = "1", nombre1 = paste("ALOJAMIENTO INVENTADO", 1:4), municve1 = c("001", "15", "039", "050"),
    municip1 = c("AGUASCALIENTES", "CUAUHT\u00c9MOC", "GUADALAJARA", "M\u00c9RIDA"), latitud1 = c("21.880000", "19.430000", "20.670000", "NO APLICA"),
    longitu1 = c("-102.290000", "-099.150000", "-103.350000", "NO APLICA"), totalca1 = c("40", "NSS", "95", "60")
  )),
  catalogos = list(entidad_a = entidad_a)
))

# Edición 2024: cambio climático -------------------------------------------------------
escribir_zip_crudo("cnge2024_clima.zip", entradas(
  2024,
  indice = c(
    climatic = "Cambio clim\u00e1tico, en una perspectiva de gesti\u00f3n sostenible de la entidad federativa, al cierre del a\u00f1o 2023.",
    munclima = "Nombres de los municipios donde fue aplicado el programa en materia de cambio clim\u00e1tico, al cierre del a\u00f1o 2023."
  ),
  datos = list(
    climatic = tabla(entidad_a = clave, pro_acc_ca = c("1", "1", "2", "9"), pro_num_ca = c("4", "1", "NA", "NSS")),
    munclima = tabla(id_mpio = c("7766", "7767", "7768"), id_prog = c("11772", "11772", "11773"), entidad_a = c("1", "1", "31"),
                     ag_cve_mpi = c("1", "11", "50"), ag_nom_mpi = c("AGUASCALIENTES", "SAN FRANCISCO DE LOS ROMO", "M\u00c9RIDA"))
  ),
  catalogos = list(entidad_a = entidad_a, pro_acc_ca = tabla(pro_acc_ca = c("0", "1", "2", "9"), descrip = c(si_no, "No se sabe"))),
  diccionarios = list(
    climatic = diccionario(c("entidad_a", "pro_acc_ca", "pro_num_ca"), c("Clave de la entidad federativa", "Ejecut\u00f3 programas", "N\u00famero de programas")),
    muclima = diccionario(c("id_mpio", "id_prog", "entidad_a", "ag_cve_mpi", "ag_nom_mpi"),
                          c("Consecutivo", "Id de los programas", "Clave de la entidad federativa", "Clave del municipio", "Nombre del municipio"))
  )
))

# Edición 2023: otros temas ------------------------------------------------------------
# prootros, separada con tabuladores: solo lleva comillas el texto que trae comas
con_tabuladores <- function(...) paste(..., sep = "\t")
escribir_zip_crudo("cnge2023_otros.zip", entradas(
  2023,
  indice = c(
    prootros = "Otro tipo de programas, al cierre del a\u00f1o 2022.",
    munotros = "Nombres de los municipios donde fueron aplicados otro tipo de programas, al cierre del a\u00f1o 2022."
  ),
  datos = list(
    prootros = c(
      con_tabuladores("id_prog", "entidad_a", "nom_pro", "rubotros", "esp_rubro", "mnto_fto", "mpios"),
      con_tabuladores("12872", "1", "BRIGADAS INVENTADAS", "2", "", "350000", "2"),
      con_tabuladores("12609", "14", "\"PROGRAMA DE PREVENCI\u00d3N, CONTROL Y COMBATE\"", "1", "", "2647000", "2"),
      con_tabuladores("12610", "31", "OTRO PROGRAMA", "9", "NO APLICA", "NA", "1")
    ),
    munotros = c(
      "id_mpio,id_prog,entidad_a,ag_cve_mpi,ag_nom_mpi",
      "51069,12872,1,1,\"AGUASCALIENTES\t\t\t", "\"", "51070,12609,14,39,GUADALAJARA"
    )
  ),
  catalogos = list(entidad_a = entidad_a, rubotros = tabla(rubotros = c("1", "2", "9"), descrip = c("Control de incendios forestales", "Brigadas rurales", "Otro")))
))

# Edición 2023: gobierno, medio ambiente y sector productivo ---------------------------
escribir_zip_crudo("cnge2023_productivo.zip", entradas(
  2023,
  indice = c(
    gobmasep = "Programas para impulsar la sostenibilidad de las actividades productivas, al cierre del a\u00f1o 2022.",
    prospmai = "Informaci\u00f3n de los programas para impulsar la sostenibilidad de las actividades productivas, al cierre del a\u00f1o 2022."
  ),
  datos = list(
    gobmasep = tabla(entidad_a = clave, pro_sosten = c("1", "2", "1", "2"), sis_inf_am = c("1", "", "1", "")),
    prospmai_cnge_2023 = tabla(id_act_obj = c("1700", "1701"), id_actpro = c("2352", "2353"), entidad_a = c("1", "14"),
                               nom_prog = c("PROGRAMA UNO", "PROGRAMA DOS"), mnto_proj = c("1200", "NSS"))
  ),
  catalogos = list(entidad_a = entidad_a)
))

# Edición 2022: resguardo de la información catastral ----------------------------------
# En esta tabla, siaplica no vale 1, sino el código de la opción
escribir_zip_crudo("cnge2022_resguardo.zip", entradas(
  2022, separador = "\\",
  indice = c(
    m1s5p31 = "Caracter\u00edsticas del sistema de gesti\u00f3n catastral empleado por el catastro de la entidad federativa, durante el a\u00f1o 2021.",
    m1s5p32 = "Uso del sistema de gesti\u00f3n catastral por los municipios, durante el a\u00f1o 2021."
  ),
  datos = list(
    m1s5p31 = tabla(entidad_a = rep(clave, each = 3), caracsgc_a = rep(c("1", "2", "3"), 4),
                    siaplica = c("1", "2", "3", "0", "0", "0", "1", "0", "3", "NSS", "NSS", "NSS")),
    m1s5p32 = tabla(entidad_a = clave, rensnn1 = c("1", "0", "2", "NSS"))
  ),
  catalogos = list(
    entidad_a = entidad_a, caracsgc_a = tabla(caracsgc_a = c("0", "1", "2", "3"), descrip = c("No aplica", "Administraci\u00f3n del padr\u00f3n", "Consultas", "Reportes")),
    # Solo la primera columna viene sin ceros a la izquierda
    ubicageo_e = tabla(ubicageo_e = c("0", "1001", "31050"), entidad = c("00", "01", "31"), descenti = c("No aplica", "Aguascalientes", "Yucat\u00e1n"),
                       municipi = c("00000", "01001", "31050"), descmpio = c("No aplica", "Aguascalientes", "M\u00e9rida"))
  )
))

# Edición 2022: certificación ambiental ------------------------------------------------
# El índice y el diccionario describen certambi; en su lugar está el catálogo
certi_ambi <- tabla(certi_ambi = c("0", "1", "2", "9"), descrip = c("No aplica", "S\u00ed", "No", "No sabe"))
escribir_zip_crudo("cnge2022_certificacion.zip", entradas(
  2022,
  indice = c(
    certambi = "Certificaci\u00f3n ambiental en la entidad federativa, al cierre del a\u00f1o 2021.",
    insceamb = "Nombre de las instituciones que cuentan con certificaci\u00f3n ambiental, al cierre del a\u00f1o 2021."
  ),
  datos = list(
    certi_ambi = certi_ambi,
    insceamb = tabla(id_ceramb = c("9", "10"), entidad_a = c("14", "31"), dep_certif = c("INSTITUCI\u00d3N A", "INSTITUCI\u00d3N B"), tipo_certi = c("3", "2"))
  ),
  catalogos = list(certi_ambi = certi_ambi, entidad_a = entidad_a),
  diccionarios = list(
    certambi = diccionario(c("entidad_a", "certi_ambi"), c("Clave de la entidad federativa", "El gobierno estatal certific\u00f3 el trabajo de alguna instituci\u00f3n")),
    insceamb = diccionario(c("id_ceramb", "entidad_a"), c("Consecutivo", "Clave de la entidad federativa"))
  )
))

# Edición 2021: justicia cívica de la Ciudad de México ---------------------------------
escribir_zip_crudo("cnge2021_justicia.zip", entradas(
  2021,
  indice = c(m3s2p1 = "Personal adscrito a los juzgados c\u00edvicos del Gobierno de la Ciudad de M\u00e9xico, seg\u00fan cargo y sexo, al cierre del a\u00f1o 2020."),
  datos = list(m3s2p1 = tabla(entidad_b = "9", cargfunc_m = c("1", "2"), sexostt = c("26", "28"), sexos1 = c("14", "13"), sexos2 = c("12", "15"))),
  catalogos = list(
    entidad_b = tabla(entidad_b = "9", descrip = "Ciudad de M\u00e9xico"),
    cargfunc_m = tabla(cargfunc_m = c("1", "2"), descrip = c("Jueces c\u00edvicos", "Secretarios"))
  )
))

# Edición 2021: atmósfera --------------------------------------------------------------
escribir_zip_crudo("cnge2021_atmosfera.zip", entradas(
  2021,
  indice = c(
    atmosfer = "Atm\u00f3sfera, en una perspectiva de gesti\u00f3n sostenible de la entidad federativa, al cierre del a\u00f1o 2020.",
    proatmos = "Programas en materia de atm\u00f3sfera, al cierre del a\u00f1o 2020.",
    munatmos = "Nombres de los municipios donde fue aplicado el programa en materia de atm\u00f3sfera, al cierre del a\u00f1o 2020."
  ),
  datos = list(
    atmosfer = tabla(entidad_a = clave, pro_acc_at = "1", pro_num_at = c("1", "3", "2", "1")),
    proatmos = tabla(id_prog = c("41", "1241"), entidad_a = c("1", "31"), nom_pro = c("CALIDAD DEL AIRE\t\t", "OTRO PROGRAMA"), rubro = c("3", "1"), mpios = c("1", "2")),
    # La segunda fila es de Yucatán, por su programa, pero viene sin entidad
    munatmos = tabla(id_mpio = c("1417", "1418"), id_prog = "1241", entidad_a = c("31", ""), ag_cve_mpi = c("50", "102"), ag_nom_mpi = c("M\u00c9RIDA", "VALLADOLID"))
  ),
  catalogos = list(entidad_a = entidad_a, munpro = tabla(munpro = c("0", "1", "2"), descrip = c("No aplica / sin respuesta", "Todos los municipios", "Solo algunos")))
))

# Edición 2021: faltas cívicas ----------------------------------------------------------
# 10300 es la suma de 10301 y 10302. En el censo, la lista de sí o no (m1s14p30) es del
# registro público
faltas <- c("10100", "10300", "10301", "10302", "19999")
escribir_zip_crudo("cnge2021_faltas.zip", entradas(
  2021, separador = "\\",
  indice = c(
    m3s3p8 = "Faltas c\u00edvicas registradas en los procedimientos administrativos iniciados por los juzgados c\u00edvicos, seg\u00fan tipo, durante el a\u00f1o 2020.",
    m1s14p30 = "Elementos de los formatos del registro, durante el a\u00f1o 2020."
  ),
  datos = list(
    m3s3p8 = tabla(entidad_b = "9", contrave_b = "1", faltcivi_c = faltas, totalca1 = c("2781", "150", "90", "60", "12")),
    m1s14p30 = tabla(entidad_a = rep(clave, each = 5), compelec_a = rep(faltas, 4), rensnn1 = rep(c("1", "1", "1", "1", "2"), 4))
  ),
  catalogos = list(entidad_b = tabla(entidad_b = "9", descrip = "Ciudad de M\u00e9xico"),
                   faltcivi_c = tabla(faltcivi_c = faltas, descrip = paste("Falta c\u00edvica", 1:5)))
))

# Edición 2021: trámites del registro público --------------------------------------------
# Un nivel más que en las faltas: 10000 es la suma de 10100 a 19900, y 10100, la de 10101 a
# 10109. Hay claves de cinco y de seis dígitos
tramites <- c(
  "10000", "10100", "10101", "10102", "10109", "10200", "19900", "20000", "20100", "20200", "30000",
  "100000", "100100", "100200"
)
escribir_zip_crudo("cnge2021_tramites.zip", entradas(
  2021,
  indice = c(m1s14p32 = "Tr\u00e1mites o servicios brindados y la cantidad realizada, durante el a\u00f1o 2020."),
  datos = list(m1s14p32 = tabla(
    entidad_a = rep(c("1", "31"), each = 14), servtram_a = rep(tramites, 2),
    totalca1 = c(
      "15", "6", "3", "2", "1", "4", "5", "5", "2", "3", "7", "10", "8", "2",
      "12", "9", "4", "4", "1", "3", "0", "6", "6", "0", "NSS", "3", "1", "2"
    )
  )),
  catalogos = list(entidad_a = entidad_a, servtram_a = tabla(servtram_a = tramites, descrip = paste("Tr\u00e1mite", 1:14)))
))

message("Muestras escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
