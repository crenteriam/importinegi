# Genera los archivos de muestra con los que se prueba cngf() sin conexion
# (tests/testthat/fixtures/cngf).
#
# Uso, desde la carpeta raiz del paquete, en Linux o macOS:
#
#   Rscript data-raw/muestras_cngf.R
#
# Los datos son inventados. Imitan la forma de los archivos del Censo Nacional de Gobierno
# Federal (CNGF), que se leyeron completos el 30 de diciembre de 2026 (148 zip y 1,393
# tablas). Los nombres de las tablas y de las columnas son los del INEGI. Cada muestra
# reproduce una de las formas que la función debe leer:
#
#   cngf2025_personal    Recursos humanos de las instituciones: una tabla por pregunta,
#                        índice, diccionario por tabla y entradas con "\" y con "/" como
#                        separador en el mismo zip. Siglas ("NSS") y "NO APLICA".
#   cngf2025_pemex       Recursos humanos de Petróleos Mexicanos: tablas con la clave
#                        consolidada (278) y sus empresas. En dos se cuenta dos veces; en la de
#                        personas titulares y en la de respuestas de sí o no, no.
#   cngf2025_inmuebles   Bienes inmuebles: una tabla con las dos claves consolidadas y la
#                        lista de inmuebles, con coordenadas y con el municipio "34999".
#   cngf2024_programas   Registro de programas sociales: cantidades con comas de miles y la
#                        población por municipio, con ceros que no son una medición.
#   cngf2024_contratos   Registro de contratos: montos con signo de pesos y con comas, claves
#                        de entidad sin ceros a la izquierda y las siglas _rdecp_cngf2024.
#   cngf2023_contratos   El mismo registro en 2023: "No identificado" en el monto, el ramo y la
#                        unidad responsable, y un catálogo de instituciones con cinco columnas.
#   cngf2023_inmuebles   Lista de inmuebles con colonias que perdieron la Ñ.
#   cngf2019_personal    Recursos humanos de 2019: la bitácora de cambios entre las tablas, el
#                        diccionario con forma de reporte y las claves consolidadas de esos
#                        años (5700 y 17400).
#   cngf2019_estructura  Estructura organizacional de 2019: el diccionario de otro tema entre
#                        los catálogos.
#   cngf2017_personal    Recursos humanos de 2017: archivos sin las siglas del censo, y
#                        empresas que ya no son parte del consolidado de Petróleos Mexicanos.
#
# Las entradas con "\" se guardan así solo si el script corre en Linux o macOS: en
# Windows, "\" separa carpetas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
if (.Platform$OS.type == "windows") {
  stop("Este script debe ejecutarse en Linux o macOS (ver el comentario inicial).")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "cngf")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

lineas_csv <- function(datos) {
  utils::capture.output(utils::write.csv(datos, row.names = FALSE, na = ""))
}
entrada <- function(nombre, contenido) {
  list(nombre = charToRaw(nombre), contenido = if (is.data.frame(contenido)) lineas_csv(contenido) else contenido)
}
cantidad <- "0-999999999999999, NA, NSS, ND, NP, NULL"
diccionario <- function(columna, descripcion, codigo = cantidad) {
  tabla(COLUMNA = columna, DESCRIPCION = descripcion, ORIGEN = "SECC II", TIPO_DATO = "Car\u00e1cter", LONGITUD = "20",
        CODIGO_VALIDO = codigo)
}

# Edición 2025: recursos humanos de las instituciones ----------------------------------
instituciones <- c("OFICINA DE LA PRESIDENCIA", "SECRETARIA A", "INSTITUTO B")
escribir_zip_crudo("cngf2025_personal.zip", list(
  entrada("readme.txt", "Muestra inventada"),
  entrada("conjunto_de_datos/0_indice_cngf2025.csv", tabla(
    ARCHIVO = c("m1s2p2", "m1s2p3", "m1s2p14"),
    CONTENIDO = c(
      "Personal que ingres\u00f3 a las instituciones, seg\u00fan sexo, durante el a\u00f1o 2024.",
      "Personal adscrito a las instituciones, seg\u00fan sexo, al cierre del a\u00f1o 2024.",
      "Instituciones, seg\u00fan existencia de alguna unidad administrativa responsable de la capacitaci\u00f3n."
    )
  )),
  # Una institución sin el dato: la sigla se conserva y la columna queda como texto
  entrada("conjunto_de_datos\\m1s2p2_cngf2025.csv", tabla(
    instadmi_j = c("1", "2", "3"), sexostt = c("15", "NSS", "80"), sexos1 = c("7", "NSS", "38"), sexos2 = c("8", "NSS", "42")
  )),
  entrada("conjunto_de_datos/m1s2p3_cngf2025.csv", tabla(
    instadmi_j = c("1", "2", "3"), sexostt = c("150", "4200", "830"), sexos1 = c("70", "2100", "400"), sexos2 = c("80", "2100", "430")
  )),
  entrada("conjunto_de_datos\\m1s2p14_cngf2025.csv", tabla(
    instadmi_j = c("1", "2", "3"), rnspni1 = c("1", "2", "1"), nombre1 = c("UNIDAD A", "NO APLICA", "UNIDAD C")
  )),
  entrada("catalogos/instadmi_j_cngf2025.csv", tabla(instadmi_j = c("1", "2", "3"), descrip = instituciones)),
  entrada("catalogos\\rnspni1_cngf2025.csv", tabla(rnspni1 = c("0", "1", "2"), descrip = c("No aplica", "S\u00ed", "No"))),
  entrada("diccionario_de_datos/diccionario_de_datos_m1s2p2_cngf2025.csv", diccionario(
    c("instadmi_j", "sexostt", "sexos1", "sexos2"), c("Instituci\u00f3n", "Total", "Hombres", "Mujeres")
  )),
  entrada("diccionario_de_datos\\diccionario_de_datos_m1s2p3_cngf2025.csv", diccionario(
    c("instadmi_j", "sexostt", "sexos1", "sexos2"), c("Instituci\u00f3n", "Total", "Hombres", "Mujeres")
  )),
  entrada("diccionario_de_datos/diccionario_de_datos_m1s2p14_cngf2025.csv", diccionario(
    c("instadmi_j", "rnspni1", "nombre1"), c("Instituci\u00f3n", "Existencia de la unidad", "Nombre de la unidad")
  )),
  entrada("metadatos\\metadatos_cngf_2025.txt", "Muestra inventada")
))

# Edición 2025: recursos humanos de Petróleos Mexicanos ----------------------------------
pemex <- c("278", "279", "280", "281", "282")
catalogo_pemex <- tabla(
  inspemex_d = c(pemex, "283", "2789"),
  descrip = c("PETROLEOS MEXICANOS CONSOLIDADO", "PEMEX EXPLORACION Y PRODUCCION", "PEMEX LOGISTICA",
              "PEMEX TRANSFORMACION INDUSTRIAL", "PEMEX CORPORATIVO", "No identificado", "No especificado")
)
escribir_zip(
  "cngf2025_pemex.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_cngf2025.csv" = tabla(
      ARCHIVO = c("m2s1p5", "m2s1p6", "m2s1p7", "m2s1p18", "m2s1p19"),
      CONTENIDO = c(
        "Personas titulares de las instituciones, seg\u00fan caracter\u00edsticas, al cierre del a\u00f1o 2024.",
        "Personal que ingres\u00f3 a las instituciones, seg\u00fan sexo, durante el a\u00f1o 2024.",
        "Personal adscrito a las instituciones, seg\u00fan sexo, al cierre del a\u00f1o 2024.",
        "Existencia de alguna \u00e1rea responsable de la capacitaci\u00f3n del personal.",
        "Acciones formativas impartidas, seg\u00fan medio de presentaci\u00f3n, durante el a\u00f1o 2024."
      )
    ),
    # Personas titulares: la edad del consolidado no es la suma de las demás
    "conjunto_de_datos/m2s1p5_cngf2025.csv" = tabla(
      inspemex_d = pemex, sexo_i = c("1", "2", "1", "1", "2"), edades = c("60", "55", "48", "61", "52"),
      totalca1 = c("90000", "80000", "70000", "75000", "72000"), antigu_a = c("10", "12", "NSS", "30", "8")
    ),
    # Cantidades chicas: el consolidado es la suma en todas las columnas
    "conjunto_de_datos/m2s1p6_cngf2025.csv" = tabla(
      inspemex_d = c(pemex, "2789"), sexostt = c("8", "3", "1", "2", "2", "0"), sexos1 = c("5", "2", "1", "1", "1", "0"),
      sexos2 = c("3", "1", "0", "1", "1", "0")
    ),
    "conjunto_de_datos/m2s1p7_cngf2025.csv" = tabla(
      inspemex_d = c(pemex, "2789"), sexostt = c("1000", "400", "250", "200", "140", "10"),
      sexos1 = c("600", "300", "150", "100", "50", "0"), sexos2 = c("400", "100", "100", "100", "90", "10")
    ),
    "conjunto_de_datos/m2s1p18_cngf2025.csv" = tabla(rnspni1 = "1", nombre1 = "UNIDAD D"),
    # Respuestas de sí (1), y una cantidad que solo dio el consolidado
    "conjunto_de_datos/m2s1p19_cngf2025.csv" = tabla(
      inspemex_d = pemex, acfoic1 = c("1", "1", "1", "1", "1"), acfoic2 = c("1", "1", "NA", "NA", "NA"),
      sexostt = c("500", "NSS", "NSS", "NSS", "NSS")
    ),
    "catalogos/inspemex_d_cngf2025.csv" = catalogo_pemex,
    "catalogos/sexo_i_cngf2025.csv" = tabla(sexo_i = c("0", "1", "2"), descrip = c("No aplica", "Hombre", "Mujer")),
    "catalogos/rnspni1_cngf2025.csv" = tabla(rnspni1 = c("0", "1", "2"), descrip = c("No aplica", "S\u00ed", "No")),
    "diccionario_de_datos/diccionario_de_datos_m2s1p7_cngf2025.csv" = diccionario(
      c("inspemex_d", "sexostt", "sexos1", "sexos2"), c("Instituci\u00f3n", "Total", "Hombres", "Mujeres")
    )
  ),
  otros = list("metadatos/metadatos_cngf_2025.txt" = "Muestra inventada")
)

# Edición 2025: bienes inmuebles --------------------------------------------------------
# Las dos claves consolidadas en la tabla de todas las instituciones
escribir_zip(
  "cngf2025_inmuebles.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_cngf2025.csv" = tabla(
      ARCHIVO = c("m1s9p1", "m1s9p1cp"),
      CONTENIDO = c("Bienes inmuebles de las instituciones, seg\u00fan tipo de posesi\u00f3n, al cierre del a\u00f1o 2024.",
                    "Bienes inmuebles de las instituciones, seg\u00fan ubicaci\u00f3n geogr\u00e1fica, al cierre del a\u00f1o 2024.")
    ),
    "conjunto_de_datos/m1s9p1_cngf2025.csv" = tabla(
      instadmi_l = c("1", "2", "278", "279", "280", "2789", "283", "284", "285", "295"),
      biepostt = c("5", "20", "90", "60", "20", "10", "40", "25", "15", "3"),
      biepos1 = c("4", "15", "80", "50", "20", "10", "30", "20", "10", "3"),
      biepos2 = c("1", "5", "10", "10", "0", "0", "10", "5", "5", "0")
    ),
    "conjunto_de_datos/m1s9p1cp_cngf2025.csv" = tabla(
      numeral = c("1", "2", "3"), nombre1 = c("INMUEBLE A", "INMUEBLE B", "INMUEBLE C"), posesion_g = c("1", "2", "1"),
      enticve1 = c("9", "01", "34"), entifed1 = c("CIUDAD DE MEXICO", "AGUASCALIENTES", "NO IDENTIFICADO"),
      municve1 = c("3", "001", "34999"), municip1 = c("COYOACAN", "AGUASCALIENTES", "NO IDENTIFICADO"),
      colonia1 = c("CENTRO", "LAS FLORES", "CHICAGO"), latitud1 = c("19.3500", "21.88", "NO APLICA"),
      longitu1 = c("-099.1600", "-102.29", "NO APLICA")
    ),
    "catalogos/instadmi_l_cngf2025.csv" = tabla(
      instadmi_l = c("1", "2", "278", "279", "280", "2789", "283", "284", "285", "2839", "295"),
      descrip = c("OFICINA DE LA PRESIDENCIA", "SECRETARIA A", "PETROLEOS MEXICANOS CONSOLIDADO", "PEMEX EXPLORACION Y PRODUCCION",
                  "PEMEX LOGISTICA", "PEMEX No especificado", "COMISION FEDERAL DE ELECTRICIDAD CONSOLIDADO", "CFE GENERACION I",
                  "CFE DISTRIBUCION", "CFE No especificado", "No identificado")
    ),
    "catalogos/posesion_g_cngf2025.csv" = tabla(posesion_g = c("1", "2"), descrip = c("Propio", "Rentado"))
  )
)

# Edición 2024: registro de programas sociales -------------------------------------------
# El programa 1 tiene la población por municipio; el 2, solo por entidad; el 3 no la tiene
municipios <- c("1001", "1002", "1999", "2001", "2999", "99999")
escribir_zip(
  "cngf2024_programas.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_rdeps_cngf2024.csv" = tabla(
      ARCHIVO = c("poblacion_atend_mpio", "prog_sociales"),
      CONTENIDO = c("Poblaci\u00f3n atendida por los programas sociales, seg\u00fan municipio, durante el a\u00f1o 2023.",
                    "Programas sociales de las instituciones, seg\u00fan caracter\u00edsticas, durante el a\u00f1o 2023.")
    ),
    "conjunto_de_datos/prog_sociales_rdeps_cngf2024.csv" = tabla(
      id_programa_social = c("1", "2", "3"), nombre_programa_social = c("PROGRAMA A", "PROGRAMA B", "PROGRAMA C"),
      id_instituciones_encargada_1 = c("2", "3", "3"), presupuesto_ejercido = c("1,250,300", "985", "12,000.50"),
      ambito_atencion = c("1", "2", "2"), poblacion_atendida_personas = c("1,765", "320", "NA"),
      poblacion_atendida_institucion = c("NA", "NA", "12"), poblacion_atendida_territo_esp = c("NO APLICA", "NO APLICA", "NO APLICA")
    ),
    "conjunto_de_datos/poblacion_atend_mpio_rdeps_cngf2024.csv" = tabla(
      id_programa_social = rep(c("1", "2", "3"), each = 6), id_municipio = rep(municipios, 3),
      nombre_municipio = rep(c("AGUASCALIENTES", "ASIENTOS", "NO IDENTIFICADO", "ENSENADA", "NO IDENTIFICADO", "NO IDENTIFICADO"), 3),
      total_poblacion = c("1,500", "200", "0", "0", "65", "0", "0", "0", "120", "0", "200", "0", "0", "0", "0", "0", "0", "0")
    ),
    "catalogos/ambito_atencion_rdeps_cngf2024.csv" = tabla(
      ambito_atencion = c("0", "1", "2"), descrip = c("No aplica", "Nacional", "Estatal")
    ),
    "diccionario_de_datos/diccionario_de_datos_poblacion_atend_mpio_rdeps_cngf2024.csv" = diccionario(
      c("id_programa_social", "id_municipio", "nombre_municipio", "total_poblacion"),
      c("Identificador del programa", "Clave del municipio", "Nombre del municipio", "Poblaci\u00f3n atendida")
    )
  )
)

# Registro de contratos -------------------------------------------------------------------
# Edición 2024: los montos, con y sin signo
escribir_zip(
  "cngf2024_contratos.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_rdecp_cngf2024.csv" = tabla(
      ARCHIVO = "contrataciones_publicas", CONTENIDO = "Contratos de las instituciones, seg\u00fan caracter\u00edsticas, durante el a\u00f1o 2023."
    ),
    "conjunto_de_datos/contrataciones_publicas_rdecp_cngf2024.csv" = tabla(
      id_contrato = c("3100001", "3100002", "3100003", "3100004", "3100005"),
      codigo_expediente = c("2500001", "2500002", "2500003", "2500004", "2500005"),
      numero_procedimiento = c("AA-02", "AA-03", "LO-04", "IA-05", "LA-06"), fecha_publicacion = "02/01/2023",
      entidad_federativa = c("9", "1", "31", "99", "14"), id_instituciones = c("2", "3", "2", "2", "3"),
      nombre_institucion = c("SECRETARIA A", "INSTITUTO B", "SECRETARIA A", "SECRETARIA A", "INSTITUTO B"),
      tipo_materia = c("1", "1", "2", "1", "1"), fecha_fallo = c("05/01/2023", "NO APLICA", "10/01/2023", "NO IDENTIFICADA", "11/01/2023"),
      monto_contrato = c("36570", "$36,570.00", "$1,250,000.50", "$980.00", "2000"),
      moneda_contrato = c("1", "1", "1", "1", "3"),
      razon_social_provedor_contrati = c("COMPA&IA UNO", "M&M", "EMPRESA TRES", "EMPRESA CUATRO", "EMPRESA CINCO")
    ),
    "catalogos/entidad_federativa_rdecp_cngf2024.csv" = tabla(
      entidad_federativa = c("1", "9", "14", "31", "99"),
      descrip = c("Aguascalientes", "Ciudad de M\u00e9xico", "Jalisco", "Yucat\u00e1n", "No identificado")
    ),
    "catalogos/moneda_contrato_rdecp_cngf2024.csv" = tabla(
      moneda_contrato = c("0", "1", "2", "3"), descrip = c("No aplica", "Peso mexicano", "Euro", "D\u00f3lar estadounidense")
    ),
    "catalogos/tipo_materia_rdecp_cngf2024.csv" = tabla(
      tipo_materia = c("0", "1", "2"), descrip = c("No aplica", "Adquisiciones, arrendamientos y servicios", "Obra p\u00fablica")
    ),
    "diccionario_de_datos/diccionario_de_datos_contrataciones_publicas_rdecp_cngf2024.csv" = diccionario(
      c("id_contrato", "monto_contrato", "moneda_contrato"), c("Identificador del contrato", "Monto del contrato", "Moneda del monto")
    )
  ),
  otros = list("readme.txt" = "Muestra inventada", "diccionario_de_datos/readme.txt" = "Muestra inventada")
)

# Edición 2023: un monto sin identificar, el ramo y la unidad responsable
escribir_zip(
  "cngf2023_contratos.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_rdecp_cngf2023.csv" = tabla(
      ARCHIVO = "contrataciones_publicas", CONTENIDO = "Contratos de las instituciones, seg\u00fan caracter\u00edsticas, durante el a\u00f1o 2022."
    ),
    "conjunto_de_datos/contrataciones_publicas_rdecp_cngf2023.csv" = tabla(
      id_contrato = c("2900001", "2900002", "2900003"), codigo_expediente = c("2300001", "2300002", "2300003"),
      entidad_federativa = c("9", "14", "99"), id_institucion = c("1", "2", "2"), ramo = c("2", "6", "6"),
      unidad_responsable = c("000", "100", "G1C"), monto_contrato = c("1500.5", "No identificado", "820"),
      moneda_contrato = c("1", "1", "1")
    ),
    "catalogos/id_institucion_rdecp_cngf2023.csv" = tabla(
      id_institucion = c("1", "2"), id = c("2-000", "6-100"), ramo = c("2", "6"), unidad_responsable = c("000", "100"),
      nombre_institucion = c("Oficina de la Presidencia", "Secretar\u00eda A")
    )
  )
)

# Edición 2023: lista de inmuebles con colonias sin su Ñ -----------------------------------
escribir_zip(
  "cngf2023_inmuebles.zip",
  tablas = list(
    "conjunto_de_datos/0_indice_cngf2023.csv" = tabla(
      ARCHIVO = "m2bs2p4cp", CONTENIDO = "Bienes inmuebles de las instituciones, seg\u00fan ubicaci\u00f3n geogr\u00e1fica, al cierre del a\u00f1o 2022."
    ),
    "conjunto_de_datos/m2bs2p4cp_cngf2023.csv" = tabla(
      numeral = c("1", "2", "3", "4"), integra1 = c("INMUEBLE A", "INMUEBLE B", "INMUEBLE C", "\u00bfINMUEBLE D?"),
      enticve1 = c("26", "9", "15", "NO APLICA"), entifed1 = c("SONORA", "CIUDAD DE MEXICO", "MEXICO", "NO APLICA"),
      municve1 = c("48", "010", "104", "NO APLICA"), municip1 = c("PUERTO PE\u00d1ASCO", "ALVARO OBREGON", "TLALNEPANTLA", "NO APLICA"),
      colonia1 = c("PUERTO PE?ASCO", "OBREG?N", "LA CA?ADA", "NO APLICA"), latitud1 = c("31.31", "19.36", "19.54", "NO APLICA"),
      longitu1 = c("-113.53", "-99.19", "-99.19", "NO APLICA")
    )
  )
)

# Edición 2019 --------------------------------------------------------------------------
# El diccionario tiene forma de reporte. La bitácora de cambios está en la carpeta de las tablas
instituciones_2019 <- tabla(
  afp_inst = c("100", "5700", "5701", "5702", "5799", "17400", "17401", "17403", "17499", "99999"),
  descrip = c(
    "Instituto B", "Comisi\u00f3n Federal de Electricidad (consolidado)",
    "Comisi\u00f3n Federal de Electricidad - Comisi\u00f3n Federal de Electricidad", "Comisi\u00f3n Federal de Electricidad - CFE Distribuci\u00f3n",
    "Comisi\u00f3n Federal de Electricidad - No especificado", "Petr\u00f3leos Mexicanos (consolidado)",
    "Petr\u00f3leos Mexicanos - Petr\u00f3leos Mexicanos", "Petr\u00f3leos Mexicanos - Pemex Exploraci\u00f3n y Producci\u00f3n",
    "Petr\u00f3leos Mexicanos - No especificado", "No especificado"
  )
)
encabezado <- "Censo Nacional de Gobierno Federal 2019\nM\u00f3dulo 1: Estructura organizacional, recursos humanos y materiales\nTema: Recursos humanos"
reporte <- function(...) {
  celdas <- c(...)
  salida <- as.data.frame(matrix("", nrow = length(celdas), ncol = 3), stringsAsFactors = FALSE)
  salida[[1]] <- celdas
  stats::setNames(salida, c(encabezado, " ", "  "))
}
escribir_zip(
  "cngf2019_personal.zip",
  tablas = list(
    "conjunto_de_datos/persinst_cngf2019.csv" = tabla(
      afp_inst = instituciones_2019$afp_inst, per_cadm = c("1", rep("2", 9)),
      sexostt = c("300", "90", "60", "NSS", "30", "500", "100", "380", "20", "0"),
      sexos1 = c("100", "50", "40", "NSS", "10", "300", "60", "230", "10", "0"),
      sexos2 = c("200", "40", "20", "NSS", "20", "200", "40", "150", "10", "0")
    ),
    "conjunto_de_datos/dt_titul_cngf2019.csv" = tabla(nsexo_ns = c("1", "2", "0"), nrangeda = c("4", "5", "0"), vacante = c("NA", "NA", "1")),
    "conjunto_de_datos/dt_titul_bitcambios_cngf2019.csv" = tabla(
      Numero_Registro = "1", Campo = "AFP_INST", Dato_publicado = "", Dato_Nuevo = "", Observaciones = "Muestra inventada"
    ),
    "catalogos/afp_inst_cngf2019.csv" = instituciones_2019,
    "catalogos/per_cadm_cngf2019.csv" = tabla(per_cadm = c("1", "2"), descrip = c("Administraci\u00f3n Central", "Administraci\u00f3n Paraestatal")),
    "catalogos/nsexo_ns_cngf2019.csv" = tabla(nsexo_ns = c("0", "1", "2"), descrip = c("No aplica", "Hombres", "Mujeres")),
    "diccionario_de_datos/diccionario_datos_recursos_humanos_cngf2019.csv" = reporte(
      "Archivo: DT_TITUL.dbf (Contiene variables que caracterizan a los titulares, al cierre del a\u00f1o 2018.)",
      "N\u00fam.de campo",
      "Archivo: PERSINST.dbf (Contiene variables que caracterizan al personal de las instituciones, seg\u00fan sexo, al cierre del a\u00f1o 2018.)"
    )
  ),
  otros = list("metadatos/metadatos_cngf_2019.txt" = "Muestra inventada")
)
escribir_zip(
  "cngf2019_estructura.zip",
  tablas = list(
    "conjunto_de_datos/instadmo_cngf2019.csv" = tabla(
      afp_inst = c("100", "5700", "5701"), per_cadm = c("1", "3", "3"), func_apf = c("1", "2", "2"), fsapf_1 = c("NA", "1", "1")
    ),
    "catalogos/afp_inst_cngf2019.csv" = instituciones_2019,
    "catalogos/diccionario_datos_recursos_materiales_cngf2019.csv" = reporte("Archivo: OTRO.dbf (Es de otro tema.)"),
    "diccionario_de_datos/diccionario_datos_estruc_organizacional_cngf2019.csv" = reporte(
      "Archivo: INSTADMO.dbf (Contiene variables que caracterizan a las instituciones, al cierre del a\u00f1o 2018.)"
    )
  )
)

# Edición 2017 --------------------------------------------------------------------------
# Los archivos no llevan las siglas del censo. Pemex Refinación ya no es parte del
# consolidado, aunque su nombre empiece igual
consolidada <- "Petr\u00f3leos Mexicanos (Pemex Consolidado)"
escribir_zip(
  "cngf2017_personal.zip",
  tablas = list(
    "conjunto_de_datos/persinst.csv" = tabla(
      inst_apf = c("100", "23700", "23701", "23702", "23799", "30600"), per_cadm = c("1", "3", "3", "3", "3", "3"),
      sexostt = c("70", "900", "500", "380", "20", "4000"), sexos1 = c("30", "600", "350", "240", "10", "3000"),
      sexos2 = c("40", "300", "150", "140", "10", "1000")
    ),
    "catalogos/inst_apf.csv" = tabla(
      inst_apf = c("100", "23700", "23701", "23702", "23799", "30600", "99999"),
      descrip = c("Instituto B", consolidada, paste(consolidada, "- Pemex Cogeneraci\u00f3n y Servicios"), paste(consolidada, "- Pemex Corporativo"),
                  paste(consolidada, "- No Especificado"), "Pemex Refinaci\u00f3n (PMXREF)", "No Especificado")
    ),
    "catalogos/per_cadm.csv" = tabla(per_cadm = c("1", "3"), descrip = c("Administraci\u00f3n Central", "Empresas Productivas del Estado")),
    "diccionario_de_datos/diccionario_de_datos_recursos_humanos_cngf2017.csv" = reporte(
      "Archivo: PERSINST.dbf (Contiene variables que caracterizan al personal de las instituciones, seg\u00fan sexo, al cierre del a\u00f1o 2016.)"
    )
  )
)

archivos <- list.files(destino, full.names = TRUE)
message(length(archivos), " muestras, ", round(sum(file.size(archivos)) / 1024, 1), " KB")
