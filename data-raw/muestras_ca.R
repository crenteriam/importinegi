# Genera los archivos de muestra con los que se prueba ca() sin conexion
# (tests/testthat/fixtures/ca).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_ca.R
#
# Requiere el paquete openxlsx (solo para escribir los XLSX).
#
# Las cifras son inventadas: los nombres de los lugares son reales, porque ca() busca con
# ellos la clave de cada municipio. Lo que imitan es la forma de los archivos del INEGI, que
# se reviso el 28 de diciembre de 2026: nombres de los archivos, de las carpetas del zip y de
# las columnas (de algunas tablas, solo las primeras), manera de escribir las areas y las
# cifras, marca de orden de bytes y finales de linea.
#
# Edicion de 2022, ca_2022_<tema>_csv.zip. CSV sin marca de orden de bytes:
#
#   04      La clave del municipio va pegada al nombre ("001 Aguascalientes").
#   11      Solo esta el nombre. Oaxaca tiene dos San Juan Mixtepec y dos San Pedro Mixtepec.
#   maq05   Trae las claves, pero con otro nombre (E03), y una columna de texto sin uso.
#   gan02   Trae las claves; un espacio en los totales y "NA" donde no aplica.
#   soc01   Por sexo, con 0 en el total de hombres y de mujeres.
#   agr01   Por cultivo, con total por area y titulos ("Anuales", "Perennes") sin cifras.
#   agr06   Por cultivo y sin total.
#   for17   Por especie y con 0 en el lugar del total.
#   02      Solo pais y entidades.
#
# Tabulados de 2022, ca2022_<tabla>.xlsx, que ca() lee en lugar del CSV: 00, mo01, agr24, gan40
# y for26. El ultimo renglon del encabezado tiene una letra por columna de datos, y las notas
# van al pie.
#
# Edicion de 2007, cagf2007_csv.zip. CSV con marca de orden de bytes y con la forma de un
# reporte. Los nombres no llevan acentos ni claves:
#
#   cag_2007_01, 08, 08a, 28, 80 y 84     Por municipio. Morelos es un municipio de Michoacan y
#                                         la entidad que sigue.
#   cage_2007_08 y 80                     Por entidad, con renglones "(Continua)".
#
# Tabulados de 2007, .xls: el 84 por municipio (el CSV no trae la primera columna) y el 80 por
# entidad (el CSV no trae una cantidad y tiene mal dos nombres).

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path("tests", "testthat", "fixtures", "ca")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")

cifra <- function(x) formatC(x, format = "f", digits = 4, drop0trailing = TRUE)
en_bytes <- function(lineas, bom) {
  texto <- charToRaw(enc2utf8(paste0(paste(lineas, collapse = "\r\n"), "\r\n")))
  if (bom) c(as.raw(c(0xef, 0xbb, 0xbf)), texto) else texto
}
# Una tabla de texto como lineas de un CSV
como_csv <- function(datos) {
  celda <- function(x) ifelse(grepl("[,\"]", x), paste0("\"", gsub("\"", "\"\"", x), "\""), x)
  c(paste(names(datos), collapse = ","), do.call(paste, c(lapply(unname(datos), celda), sep = ",")))
}
zip_de <- function(nombre, archivos, bom) {
  escribir_zip_crudo(nombre, lapply(names(archivos), function(ruta) {
    contenido <- archivos[[ruta]]
    list(nombre = charToRaw(ruta), contenido = if (is.null(contenido)) raw() else en_bytes(contenido, bom))
  }))
}

# Areas de 2022 ------------------------------------------------------------------------

areas <- data.frame(
  ent = rep(c("01", "06", "20"), c(3, 3, 4)), abr = rep(c("AGS", "COL", "OAX"), c(3, 3, 4)),
  entidad = rep(c("Aguascalientes", "Colima", "Oaxaca"), c(3, 3, 4)),
  mun = c("001", "002", "003", "001", "002", "003", "208", "209", "318", "319"),
  municipio = c(
    "Aguascalientes", "Asientos", "Calvillo", "Armer\u00eda", "Colima", "Comala",
    "San Juan Mixtepec", "San Juan Mixtepec", "San Pedro Mixtepec", "San Pedro Mixtepec"
  ),
  unidades = c(120, 340, 60, 80, 160, 40, 200, 20, 100, 140), stringsAsFactors = FALSE
)
# El pais, cada entidad y sus municipios, en ese orden
areas <- do.call(rbind, c(
  list(data.frame(ent = "00", abr = "NAL", entidad = "Estados Unidos Mexicanos", mun = "000", municipio = "",
                  unidades = sum(areas$unidades))),
  lapply(split(areas, areas$ent), function(propias) {
    total <- propias[1, ]
    total[c("mun", "municipio", "unidades")] <- list("000", "", sum(propias$unidades))
    rbind(total, propias)
  })
))
rownames(areas) <- NULL
areas$clave <- paste(areas$ent, areas$abr)
areas$nombre <- ifelse(areas$mun == "000", areas$entidad, areas$municipio)
de_municipio <- areas$mun != "000"
estatales <- areas[!de_municipio, ]

# Repite cada area con sus renglones de detalle. `detalle` es una lista de funciones que
# reciben las areas y devuelven las columnas que siguen a las del area.
con_detalle <- function(areas, detalle) {
  partes <- lapply(seq_along(detalle), function(i) cbind(orden = seq_len(nrow(areas)), parte = i, detalle[[i]](areas)))
  juntas <- do.call(rbind, partes)
  juntas <- juntas[order(juntas$orden, juntas$parte), ]
  cbind(areas[juntas$orden, ], juntas[-(1:2)])
}

# Edicion de 2022: datos abiertos --------------------------------------------------------

n <- areas$unidades
punto <- function(x) formatC(x, format = "f", digits = 1)
tabla_04 <- data.frame(
  ENT_FED = areas$clave, NOM_MUN = ifelse(de_municipio, paste(areas$mun, areas$municipio), ""),
  DESCRIPCION = areas$nombre, UP_TOTAL = punto(n), UP_SINTERR = ifelse(n < 40, "*", punto(n * 0.1)),
  UP_CONTERR = ifelse(n < 40, "*", punto(n * 0.9)),
  TOTAL_TERRENOS = cifra(2 * n), SUP_TOTAL = cifra(n * 7.2525)
)
tabla_11 <- data.frame(
  NOMBRE = areas$clave, NOM_MUN = areas$municipio,
  ENTIDAD = paste0(ifelse(areas$ent == "00", "", ifelse(de_municipio, "  ", " ")), areas$nombre),
  UP_TOTAL = punto(n), UP_AGRIC = punto(n * 0.8), SUP_AGRIC = cifra(n * 5), UP_SUPRIEG = punto(n * 0.2),
  SUP_RIEGO = cifra(n * 1.25), UP_SUPTEMP = punto(n * 0.6), SUP_TEMP = cifra(n * 3.75)
)
tabla_maq05 <- data.frame(
  NOMBRE = areas$clave, NOM_MUN = areas$municipio, ENTIDAD = tabla_11$ENTIDAD, E03 = areas$ent, CVE_MUN = areas$mun,
  TOTAL_MAQ = cifra(3 * n), TOTAL_SEMB = cifra(n), NIVEL = ifelse(areas$ent == "00", "entre 100", "entre NAL"),
  P_TOTAL_SEMB = "33.33333333333333"
)
especie <- function(tipo, texto, factor) {
  function(areas) {
    n <- areas$unidades * factor
    data.frame(
      TIPO_UNIDAD = tipo, ENT_FED_DET = if (nzchar(trimws(tipo))) texto else areas$nombre, BOV_EX_TOT = cifra(9 * n),
      EXIST_AVES_UO = cifra(200 * n), UP_EX_CABCARR = if (factor == 0.25) "NA" else cifra(n)
    )
  }
}
tabla_gan02 <- con_detalle(areas, list(
  especie(" ", "", 1),
  especie("UP con cr\u00eda de animales", "  Unidades de producci\u00f3n con cr\u00eda de animales", 0.75),
  especie("Viviendas con cr\u00eda de animales", "  Viviendas con cr\u00eda de animales   ", 0.25)
))
tabla_gan02 <- with(tabla_gan02, data.frame(
  CVE_ENT = ent, CVE_MUN = mun, ENT_ABR = clave, NOM_MUN = ifelse(nzchar(municipio), municipio, " "), TIPO_UNIDAD,
  ENT_FED_DET, BOV_EX_TOT, EXIST_AVES_UO, UP_EX_CABCARR
))
sexo <- function(valor, texto, factor) {
  function(areas) {
    data.frame(
      ESTRATO = valor, ENT_FED_SEXO = if (nzchar(valor)) texto else areas$nombre,
      UP_TOTAL = if (nzchar(valor)) "0.0" else punto(areas$unidades), UP_PERS_FISIC = punto(areas$unidades * factor)
    )
  }
}
tabla_soc01 <- con_detalle(areas, list(
  sexo("", "", 1), sexo("Hombres", "  Hombres", 0.8), sexo("Mujeres", "  Mujeres   ", 0.2)
))
tabla_soc01 <- with(tabla_soc01, data.frame(
  ENT_FED = clave, MUNICIPIO = municipio, ESTRATO, ENT_FED_SEXO, UP_TOTAL, UP_PERS_FISIC
))
cultivo <- function(valor, factor = NA, produce = TRUE) {
  function(areas) {
    n <- areas$unidades * factor
    poner <- function(x) if (is.na(factor)) rep("", nrow(areas)) else cifra(x)
    data.frame(
      CULTIVO = valor, DESCRIPCION = if (nzchar(valor)) valor else areas$nombre, UP = poner(n), SUP = poner(4 * n),
      TON = if (produce) poner(10 * n) else ""
    )
  }
}
tabla_agr01 <- con_detalle(areas, list(
  cultivo("", 1, produce = FALSE), cultivo("Anuales"), cultivo("Ma\u00edz grano blanco", 0.6), cultivo("Perennes"),
  cultivo("Agave", 0.2)
))
tabla_agr01 <- with(tabla_agr01, data.frame(
  ENT_FED = clave, NOM_MUN = municipio, CULTIVO, DESCRIPCION, UP_TOTAL = UP, SUPSEM_AGCA = SUP, TON_AGCA = TON
))
tabla_agr06 <- con_detalle(estatales, list(cultivo(""), cultivo("Perennes"), cultivo("Agave", 0.2)))
tabla_agr06 <- with(tabla_agr06, data.frame(
  ENT_FED = clave, CULTIVO, DESCRIPCION, UP_TOTAL_CUL = UP, SUPSEM_AGCA_CUL = SUP
))
pino <- function(valor, texto, factor) {
  function(areas) {
    data.frame(
      ESPECIE = valor, ENT_FED_ESPECIE = if (nzchar(trimws(valor))) texto else toupper(areas$nombre),
      UPF_AUT_PINO = punto(areas$unidades * factor), UPF_CORTE_PINO = punto(areas$unidades * factor / 2)
    )
  }
}
tabla_for17 <- con_detalle(estatales, list(
  pino(" ", "", 0), pino("Pino", "   Pino (Pinus spp)", 0.2), pino("Oyamel", "   Oyamel (Abies spp)", 0.1)
))
tabla_for17 <- with(tabla_for17, data.frame(
  CVE_ENT = ent, ENT_ABR = clave, ESPECIE, ENT_FED_ESPECIE, UPF_AUT_PINO, UPF_CORTE_PINO
))
tabla_02 <- data.frame(
  ENT_FED = estatales$clave, DESCRIPCION = estatales$nombre, SUPGEOG_TOTAL = cifra(estatales$unidades * 100.5),
  SUP_CARTOG_AG = cifra(estatales$unidades * 50.25)
)

carpetas <- list("conjunto_datos/" = NULL, "diccionario_datos/" = NULL, "metadatos/" = NULL)
zip_2022 <- function(tema, tablas) {
  names(tablas) <- paste0("conjunto_datos/ca2022_", names(tablas), ".csv")
  otros <- stats::setNames(
    list(c("NOMBRE_VARIABLE,DESCRIPCION", "UP_TOTAL,Total de unidades"), "Metadatos"),
    paste0(c("diccionario_datos/diccionario_de_datos_CA2022_", "metadatos/metadatos_CA2022_"), tema, c(".csv", ".txt"))
  )
  zip_de(paste0("ca_2022_", tema, "_csv.zip"), c(carpetas, lapply(tablas, como_csv), otros), bom = FALSE)
}
zip_2022("upagro", list(
  "04" = tabla_04, "11" = tabla_11, agr01 = tabla_agr01, agr06 = tabla_agr06, gan02 = tabla_gan02, maq05 = tabla_maq05,
  soc01 = tabla_soc01
))
zip_2022("superficie", list("02" = tabla_02))
zip_2022("upfores", list(for17 = tabla_for17))

# Edicion de 2022: tabulados en Excel ------------------------------------------------------

# Escribe un tabulado. `encabezado` son sus renglones, desde el quinto; `letras`, el ultimo, y
# `datos`, una tabla de texto. Las cifras se guardan como numeros.
tabulado_2022 <- function(clave, encabezado, letras, datos, notas) {
  columnas <- ncol(datos)
  rellenar <- function(x) c(x, rep(NA, columnas - length(x)))
  celdas <- rbind(
    rellenar(c("INEGI. Censo Agropecuario 2022", rep(NA, columnas - 2), paste0("Cuadro ca2022_", clave))),
    rellenar("Muestra con datos inventados"), rellenar("Datos de octubre de 2021 a septiembre de 2022"), NA,
    do.call(rbind, lapply(encabezado, rellenar)), c(rep(NA, columnas - length(letras)), letras), as.matrix(datos), NA,
    do.call(rbind, lapply(notas, rellenar))
  )
  dimnames(celdas) <- NULL
  libro <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(libro, paste0("ca2022_", clave))
  celdas[which(!nzchar(celdas))] <- NA
  for (i in seq_len(nrow(celdas))) {
    for (j in which(!is.na(celdas[i, ]))) {
      valor <- celdas[i, j]
      if (i > 5 && grepl("^-?[0-9]+([.][0-9]+)?$", valor)) valor <- as.numeric(valor)
      openxlsx::writeData(libro, 1, valor, startCol = j, startRow = i, colNames = FALSE)
    }
  }
  openxlsx::saveWorkbook(libro, file.path(destino, paste0("ca2022_", clave, ".xlsx")), overwrite = TRUE)
}
# Una letra por columna ("A", "B<=A", "C=% de B")
letras_de <- function(cuantas, relacion = "<=A") {
  letras <- c(LETTERS, paste0("A", LETTERS))[seq_len(cuantas)]
  c(letras[1], paste0(letras[-1], relacion))
}
fuente <- "Fuente: INEGI. Censo Agropecuario 2022"

columnas_mo01 <- 28
personas <- vapply(columnas_mo01:1, function(i) cifra(areas$unidades * i), character(nrow(areas)))
tabulado_2022(
  "mo01",
  list(c("Entidad federativa", "Municipio", "Entidad federativa y municipio", "Unidades de producci\u00f3n")),
  letras_de(columnas_mo01), data.frame(areas$clave, areas$municipio, areas$nombre, personas),
  list("Nota 1: El cuadro se sustituy\u00f3.", "* Dato reservado.", fuente)
)
plantas <- con_detalle(estatales, list(
  cultivo(""), cultivo("Anuales"), cultivo("Chile", 0.1), cultivo("Jitomate", 0.3)
))
tabulado_2022(
  "agr24",
  list(c("Entidad federativa", "Cultivo", "Entidad federativa y cultivo", "Superficie", "Producci\u00f3n obtenida")),
  c(LETTERS[1:5], "F<=B", "G<=C", "H<=D", "I<=E"),
  with(plantas, data.frame(clave, CULTIVO, DESCRIPCION, SUP, TON, UP, UP, UP, TON, UP, UP, UP)),
  list("Nota 1: El cuadro se sustituy\u00f3.", "1 Plantas: cultivos completos.", fuente)
)
aves <- estatales$unidades
tabulado_2022(
  "gan40", list(c("Entidad federativa", "Unidades de producci\u00f3n"), c(NA, "Total", "Con aves")),
  c("A", "B<=A", "C<=B", "D=% de C", paste0(LETTERS[5:11], "=% de D")),
  data.frame(
    ifelse(estatales$ent == "00", toupper(estatales$nombre), estatales$nombre), cifra(aves), cifra(aves / 2),
    cifra(aves / 4), "1.25", "90.5", "80.5", "70.5", "60.5", "50.5", "40.5", "5.5"
  ),
  list("Nota 1: No incluye viviendas.", fuente)
)
tabulado_2022(
  "for26", list(c("Especie forestal aprovechada", "Unidades de producci\u00f3n", "Producto obtenido")), letras_de(11),
  data.frame(
    c("ESTADOS UNIDOS MEXICANOS", "Pino (Pinus spp)", "Otras especies forestales"),
    vapply(1:11, function(i) c("", cifra(41 * i), cifra(22 * i)), character(3))
  ),
  list("Nota: El cuadro se sustituy\u00f3.", fuente)
)
tabulado_2022(
  "00", list(c("Concepto", "Unidades de producci\u00f3n", "Mano de obra", "Jornaleros")), LETTERS[1:3],
  data.frame(
    c("Universo de unidades de producci\u00f3n", "Unidades de producci\u00f3n activas1"), c("1500", "1260"),
    c("", "3000"), c("", "5000")
  ),
  list("Nota: El cuadro se sustituy\u00f3.", "1 Con actividad.", fuente)
)

# Areas de 2007 ------------------------------------------------------------------------------

areas_07 <- data.frame(
  nombre = c(
    "Estados Unidos Mexicanos", "Aguascalientes", "Aguascalientes", "Cosio", "Michoacan de Ocampo", "Morelia",
    "Morelos", "Morelos", "Amacuzac", "Atlatlahucan", "Oaxaca", "San Juan Mixtepec -Distr. 08-",
    "San Juan Mixtepec -Distr. 26-"
  ),
  nivel = c("n", "e", "m", "m", "e", "m", "m", "e", "m", "m", "e", "m", "m"), stringsAsFactors = FALSE
)
areas_07$unidades <- c(NA, NA, 40, 60, NA, 100, 20, NA, 80, 120, NA, 140, 20)
grupo <- cumsum(areas_07$nivel == "e")
areas_07$unidades[areas_07$nivel == "e"] <- tapply(areas_07$unidades, grupo, sum, na.rm = TRUE)[-1]
areas_07$unidades[1] <- sum(areas_07$unidades[areas_07$nivel == "e"])

# Un cuadro de 2007 como reporte: titulo, renglones vacios, encabezado, datos y notas
reporte <- function(numero, titulo, encabezado, cuerpo, notas) {
  columnas <- length(encabezado)
  vacias <- strrep(",", columnas - 1)
  celda <- function(x) ifelse(grepl(",", x), paste0("\"", x, "\""), x)
  c(
    paste0("\"INEGI. VIII Censo Agricola, Ganadero y Forestal 2007\"", vacias),
    paste0(titulo, vacias, "Cuadro ", numero), rep(vacias, 3), paste(encabezado, collapse = ","),
    apply(cuerpo, 1, function(x) paste(x, collapse = ",")), rep(vacias, 2), paste0(celda(notas), vacias),
    paste0("http://www3.inegi.org.mx/sistemas/tabuladosbasicos/default.aspx?c=17177&s=est", vacias)
  )
}
notas_07 <- c("NOTA: la informacion corresponde a las preguntas: 8.1, 8.1.A y 8.1.B.", "C = dato confidencial")
# Un bloque por cultivo o producto: su titulo, sin cifras, y un renglon por area
bloque <- function(titulo, propias, factores) {
  cifras <- vapply(factores, function(factor) {
    ifelse(propias$unidades * factor < 3, "C", cifra(propias$unidades * factor))
  }, character(nrow(propias)))
  rbind(c(titulo, rep("", length(factores))), cbind(propias$nombre, cifras))
}
por_municipio <- areas_07[-1, ]
por_entidad <- areas_07[areas_07$nivel != "m", ]
sembrada <- c("unidades_de_produccion", "ciclo_primavera_verano_2007_superficie_sembrada_(hectareas)")
algodon <- data.frame(
  nombre = c("Baja Califormia", "Mexicali", "Coahuila de Zaragoza", "Torreon"), unidades = c(50, 50, 25, 25)
)
vendidas <- c(
  "unidades_de_produccion_a", "cantidad_vendida_(toneladas)", "pais_de_destino_ee.uu.", "pais_de_destino_otro_pais"
)
# Cuadro 80 por entidad: dos productos, con espacios entre los miles en el primer total
factores_80 <- c(1, 2.5, 0.75, 0.25)
cuadro_80 <- function(aves) {
  cuerpo <- rbind(bloque("Ganado bovino", por_entidad, factores_80), bloque(aves, por_entidad, factores_80))
  cuerpo[2, 2:3] <- c("1 740", "96 384.78")
  cuerpo
}
correcto_80 <- cuadro_80("Aves de corral")
# El CSV escribe mal el segundo producto y su fila de Morelos, y no trae la cantidad de las demas
errado_80 <- cuadro_80("Avez de corral")
segundo <- (nrow(errado_80) / 2 + 2):nrow(errado_80)
errado_80[segundo, 3] <- ""
errado_80[segundo[4], 1] <- "Michoacan de Ocampo"

datos_07 <- list(
  "datos/" = NULL, "datos/c_a_g_y_f_2007_estatal/" = NULL,
  "datos/c_a_g_y_f_2007_estatal/cage_2007_08.csv" = reporte(
    8, "Unidades de produccion con cultivos por cultivo y entidad federativa",
    c("cultivo_entidad_federativa", sembrada),
    rbind(
      bloque("Algodon", por_entidad, c(1, 3)), c("(Continua)", "", ""),
      bloque("Avena Forrajera", por_entidad, c(0.5, 2))
    ),
    notas_07
  ),
  "datos/c_a_g_y_f_2007_estatal/cage_2007_80.csv" = reporte(
    80, "Unidades de produccion que reportan exportacion", c("principal_producto_entidad_federativa", vendidas),
    errado_80, notas_07
  ),
  "datos/c_a_g_y_f_2007_municipal/" = NULL,
  "datos/c_a_g_y_f_2007_municipal/cag_2007_01.csv" = reporte(
    1, "Numero y superficie total de unidades de produccion",
    c("entidad_y_municipio", "unidades_de_produccion_a", "superficie_total_(hectareas)"),
    cbind(areas_07$nombre, cifra(areas_07$unidades), cifra(areas_07$unidades * 20.5)),
    c("Nota: a Incluye a las unidades de produccion con vivero.", "b Incluye a las que venden su produccion.")
  ),
  "datos/c_a_g_y_f_2007_municipal/cag_2007_08.csv" = reporte(
    8, "Unidades de produccion con cultivos por cultivo entidad federativa y municipio",
    c("cultivo_entidad_federativa_y _municipio", sembrada),
    rbind(bloque("algodon", por_municipio, c(1, 3)), bloque("Avena_Forrajera", por_municipio, c(0.5, 2))), notas_07
  ),
  "datos/c_a_g_y_f_2007_municipal/cag_2007_08a.csv" = reporte(
    "8.A", "Unidades de produccion con algodon", c("cultivo_entidad_y_municipio", sembrada),
    bloque("algodon", algodon, c(1, 3)), "La informacion que se incluye complementa la del cuadro 8."
  ),
  "datos/c_a_g_y_f_2007_municipal/cag_2007_80.csv" = reporte(
    80, "Unidades de produccion que reportan exportacion", c("principal_producto_entidad_y_municipio", vendidas),
    bloque("Ganado Bovino", areas_07, factores_80), notas_07
  ),
  "datos/c_a_g_y_f_2007_municipal/cag_2007_84.csv" = reporte(
    84, "Unidades de produccion con bosque o selva",
    c("entidad_y_municipio", paste0("especie_utilizada_", c("pino", "encino", "cedro", "otra"))),
    bloque("", areas_07, c(0.4, 0.3, 0.2, 0.1))[-1, ], notas_07
  ),
  "metadatos/" = NULL, "metadatos/metadatos_cagf_2007.txt" = "Metadatos"
)
zip_de("cagf2007_csv.zip", datos_07, bom = TRUE)

# Edicion de 2007: tabulados en Excel -----------------------------------------------------------

# Los nombres van en mayusculas y los datos reservados, con un asterisco. `huecos` son las
# columnas vacias que siguen al nombre.
tabulado_2007 <- function(nombre, numero, titulo, encabezado, cuerpo, huecos) {
  cuerpo[cuerpo == "C"] <- "*"
  cuerpo[!nzchar(cuerpo)] <- NA
  cuerpo <- cbind(toupper(cuerpo[, 1]), matrix(NA, nrow(cuerpo), huecos), cuerpo[, -1])
  columnas <- ncol(cuerpo)
  rellenar <- function(x) c(x, rep(NA, columnas - length(x)))
  escribir_xls(file.path(destino, nombre), rbind(
    c(titulo, rep(NA, columnas - 2), paste("CUADRO", numero)), NA, NA, rellenar(encabezado), NA, cuerpo, NA,
    rellenar("NOTA: la informaci\u00f3n presentada corresponde a las preguntas: 51 y 51.1."),
    rellenar("a La suma de los parciales puede no coincidir con el total."),
    rellenar("FUENTE: INEGI. Censo Agropecuario 2007, VIII Censo Agr\u00edcola, Ganadero y Forestal.")
  ))
}
tabulado_2007(
  "Tabulado_Mpio_VIII_CAGyF_84.xls", 84, "UNIDADES DE PRODUCCI\u00d3N CON BOSQUE O SELVA",
  c("ENTIDAD Y MUNICIPIO", NA, "UNIDADES DEa PRODUCCI\u00d3Nb", "PINO", "ENCINO", "CEDRO", "OTRA"),
  bloque("", areas_07, c(1, 0.4, 0.3, 0.2, 0.1))[-1, ], huecos = 1
)
tabulado_2007(
  "Tabulado_VIII_CAGyF_80.xls", 80, "UNIDADES DE PRODUCCI\u00d3N QUE REPORTAN EXPORTACI\u00d3N",
  c("PRINCIPAL PRODUCTO", NA, "UNIDADES DE PRODUCCI\u00d3Na", "CANTIDAD VENDIDA", "EE.UU.", "OTRO PA\u00cdS"),
  correcto_80, huecos = 1
)

creados <- list.files(destino, full.names = TRUE)
print(data.frame(archivo = basename(creados), kb = round(file.size(creados) / 1024, 1)))
