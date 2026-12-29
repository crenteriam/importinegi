# Genera los archivos de muestra con los que se prueba ena() sin conexion
# (tests/testthat/fixtures/ena).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_ena.R
#
# Requiere el paquete openxlsx (solo para escribir los XLSX).
#
# Las cifras son inventadas. Las unicas del INEGI son las de las celdas que ena() corrige, que la
# funcion reconoce por su valor: salen de data-raw/ena_correcciones.csv. Lo que imitan los archivos es
# la forma de los del INEGI, que se reviso el 28 de diciembre de 2026: nombres de los archivos y de las
# carpetas del zip, columnas, etiquetas con que ena() reconoce las filas, marca de orden de bytes (en
# todos menos el de 2025) y finales de linea. De algunas tablas solo estan las primeras columnas.
#
# 2012, ena_bienal_2012_csv.zip:
#
#   agricola_ent_estimacion      Cultivos por entidad: la cifra, sus limites y su coeficiente en columnas.
#                                El Estado de Mexico lleva el nombre "Ciudad de Mexico", y dos filas tienen
#                                0 en todo.
#   pecuaria_ent_estimacion      Cuatro filas por entidad (`TIPO_DATO`). Los sementales porcinos repiten a
#                                los bovinos.
#   agropecuaria_nac_porcentaje  Del pais. Una variable tiene 0 en sus limites y en su coeficiente.
#
# 2014, ena_bienal_2014_csv.zip, y el tabulado de precision ena14_ipagri02.xlsx:
#
#   agricola_entidad             Sin la estimacion, que esta en el tabulado.
#   agropecuaria_nacional        Variables que repiten a otra.
#   pecuaria_entidad             Con dos descripciones mal en el diccionario.
#
# 2017, ena_bienal_2017_csv.zip, y cuatro tabulados:
#
#   cria01       Del pais.
#   ent_cria02   Con "Resto de entidades", que no tiene clave.
#   ent_agri03   Un cultivo con los indicadores de otro y uno con el coeficiente igual a la cifra.
#   soci01       El INEGI publica su precision para otros porcentajes.
#   mun_agri13   Por municipio, con el nombre cortado. La clave esta en el tabulado.
#   for01        Forestal: va en otro CSV.
#
# 2019, ena_bienal_2019_csv.zip, y dos tabulados de precision:
#
#   nac_soci01   Con celdas vacias donde el dato es 0 y un grupo con las cifras de otro.
#   ent_cria01   Con los nombres de las entidades escritos de varias maneras.
#   nac_cria12   Sin precision.
#
# 2025, conjunto_de_datos_ena_2025_csv.zip, y cuatro tabulados, cada uno con su ficha, sus resultados y
# su precision:
#
#   agr01        Por cultivo y entidad.
#   gan02, gan05 Comparten el total, que el CSV trae una vez.
#   gan02b       Solo esta en Excel.
#   gan19, gan19b  Aves. Las de cada entidad llevan la clave del pais.
#   soc01        Una cifra es 0 en el CSV y no en el tabulado.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path("tests", "testthat", "fixtures", "ena")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")

leer_lista <- function(nombre) {
  utils::read.csv(file.path("data-raw", nombre), colClasses = "character", encoding = "UTF-8", na.strings = character())
}
correcciones <- leer_lista("ena_correcciones.csv")
tablas <- leer_lista("ena_tablas.csv")

# Pone en las celdas que ena() corrige lo que publica el INEGI
con_errores <- function(datos, year, tabla) {
  suyas <- correcciones[correcciones$year == year & correcciones$tabla == tabla, ]
  suyas <- suyas[as.integer(suyas$fila) <= nrow(datos) & suyas$columna %in% names(datos), ]
  for (i in seq_len(nrow(suyas))) {
    datos[[suyas$columna[i]]][as.integer(suyas$fila[i])] <- suyas$publicado[i]
  }
  datos
}
# Lo que dice el registro que reconoce las filas de una tabla
valor_filtro <- function(year, tabla, columna) {
  condiciones <- strsplit(tablas$filtro[tablas$year == year & tablas$tabla == tabla], "; ", fixed = TRUE)[[1]]
  strsplit(sub("^[^:]*: ", "", condiciones[startsWith(condiciones, paste0(columna, ":"))]), " | ", fixed = TRUE)[[1]]
}

# Escritura ------------------------------------------------------------------------------------

cifra <- function(x, decimales = 4) formatC(round(x, decimales), format = "f", digits = decimales)
en_bytes <- function(lineas, bom) {
  texto <- charToRaw(enc2utf8(paste0(paste(lineas, collapse = "\r\n"), "\r\n")))
  if (bom) c(as.raw(c(0xef, 0xbb, 0xbf)), texto) else texto
}
como_csv <- function(datos) {
  celda <- function(x) ifelse(grepl("[,\"\n]", x), paste0("\"", gsub("\"", "\"\"", x), "\""), x)
  c(paste(names(datos), collapse = ","), do.call(paste, c(lapply(unname(datos), celda), sep = ",")))
}
zip_de <- function(nombre, archivos, bom = TRUE) {
  escribir_zip_crudo(nombre, lapply(names(archivos), function(ruta) {
    contenido <- archivos[[ruta]]
    if (is.data.frame(contenido)) contenido <- como_csv(contenido)
    list(nombre = charToRaw(ruta), contenido = en_bytes(contenido, bom))
  }))
}

# Escribe un Excel. Cada hoja es una matriz de textos; las cifras se guardan como numeros.
libro_de <- function(nombre, hojas) {
  libro <- openxlsx::createWorkbook()
  for (hoja in names(hojas)) {
    openxlsx::addWorksheet(libro, hoja)
    celdas <- hojas[[hoja]]
    for (i in seq_len(nrow(celdas))) {
      for (j in which(!is.na(celdas[i, ]) & nzchar(celdas[i, ]))) {
        valor <- celdas[i, j]
        if (grepl("^-?[0-9]+([.][0-9]+)?$", valor)) valor <- as.numeric(valor)
        openxlsx::writeData(libro, hoja, valor, startCol = j, startRow = i, colNames = FALSE)
      }
    }
  }
  openxlsx::saveWorkbook(libro, file.path(destino, nombre), overwrite = TRUE)
}

# Indicadores de unas estimaciones: error estandar, limites de 95 % y coeficiente de variacion
indicadores <- function(estimacion, coeficiente) {
  mitad <- 1.96 * coeficiente * abs(estimacion) / 100
  data.frame(
    estimacion, error = estimacion * coeficiente / 100, inferior = pmax(estimacion - mitad, 0),
    superior = estimacion + mitad, coeficiente
  )
}
exacto <- function(x) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = 10, drop0trailing = TRUE))

# Hoja de precision. `textos` son las columnas que identifican cada renglon; `cifras`, una lista con
# las tablas de indicadores() que van una junto a otra, y `titulos`, el encabezado de cada una. En un
# renglon que es solo un titulo, las cifras son NA.
hoja_precision <- function(titulos, textos, cifras, dice = "Estimado", notas = NULL, con_error = TRUE) {
  textos <- as.matrix(textos)
  bloques <- lapply(cifras, function(una) {
    vacias <- is.na(una$estimacion) & is.na(una$coeficiente)
    celdas <- as.matrix(as.data.frame(lapply(una[if (con_error) 1:5 else c(1, 3:5)], exacto)))
    celdas[vacias, ] <- NA
    celdas
  })
  ancho <- if (con_error) 5 else 4
  encabezado <- function(uno, otro, abajo) {
    c(rep(NA, ncol(textos)), unlist(lapply(titulos, function(titulo) {
      if (con_error) c(uno, otro, abajo) else c(uno, abajo)
    })))
  }
  de_titulos <- c(rep(NA, ncol(textos)), unlist(lapply(titulos, function(titulo) c(titulo, rep(NA, ancho - 1)))))
  columnas <- ncol(textos) + ancho * length(cifras)
  rellenar <- function(x) c(x, rep(NA, columnas - length(x)))
  celdas <- rbind(
    rellenar("INEGI. Encuesta Nacional Agropecuaria"), rellenar("Muestra con datos inventados"), NA, NA, de_titulos, NA,
    encabezado(dice, "Error est\u00e1ndar", c("L\u00edmites de confianza", NA, "Coeficiente de variaci\u00f3n")),
    encabezado(NA, NA, c("Inferior", "Superior", NA)), NA, cbind(textos, do.call(cbind, bloques)), NA,
    if (length(notas) > 0) do.call(rbind, lapply(notas, rellenar))
  )
  dimnames(celdas) <- NULL
  celdas
}
# Hoja de resultados: solo las estimaciones
hoja_resultados <- function(titulos, textos, cifras, notas = NULL) {
  textos <- as.matrix(textos)
  estimaciones <- vapply(cifras, function(una) exacto(una$estimacion), character(nrow(textos)))
  celdas <- cbind(textos, estimaciones)
  rellenar <- function(x) c(x, rep(NA, ncol(celdas) - length(x)))
  celdas <- rbind(
    rellenar("INEGI. Encuesta Nacional Agropecuaria"), rellenar("Muestra con datos inventados"), NA, NA,
    c(rep(NA, ncol(textos)), titulos), NA, celdas, NA, do.call(rbind, lapply(notas, rellenar))
  )
  dimnames(celdas) <- NULL
  celdas
}
# Tabulado de 2025: ficha, resultados y precision
libro_2025 <- function(clave, titulos, textos, cifras, notas = NULL) {
  hojas <- list(
    matrix(c("Ficha", "Muestra con datos inventados"), 1),
    hoja_resultados(titulos, textos, cifras, notas),
    hoja_precision(titulos, textos, cifras, "Estimaci\u00f3n")
  )
  names(hojas) <- c("Ficha-diagrama", paste0("ena2025_", clave), paste0("ena2025_ip", clave))
  libro_de(paste0("ena2025_", clave, ".xlsx"), hojas)
}

# Tablas de 2012 y 2014 ------------------------------------------------------------------------

definitivas <- "Cifras Definitivas"
medidas <- c(
  "Estimaci\u00f3n", "L\u00edmite de confianza inferior", "L\u00edmite de confianza superior", "Coeficiente de variaci\u00f3n"
)
# Tabla ancha: cuatro filas por area y una columna por variable. `variables` es una lista con las
# estimaciones de cada una.
ancha <- function(areas, variables, coeficiente = 5) {
  columnas <- lapply(variables, function(estimacion) {
    juntas <- indicadores(estimacion, coeficiente)
    as.vector(t(cbind(
      cifra(juntas$estimacion, 2), cifra(juntas$inferior, 2), cifra(juntas$superior, 2), cifra(juntas$coeficiente, 2)
    )))
  })
  veces <- length(variables[[1]])
  do.call(cbind, c(
    list(data.frame(TIPO_DATO = rep(medidas, veces))),
    if (!is.null(areas)) list(data.frame(ENTIDAD = rep(areas, each = 4))),
    list(as.data.frame(columnas)), list(data.frame(ESTATUS = rep(definitivas, 4 * veces)))
  ))
}
diccionario <- function(columnas, descripciones) {
  data.frame(
    COLUMNA = columnas, DESCRIPCION = descripciones, TIPO_DATO = "varchar", LONGITUD = "200", CODIGO_VALIDO = "",
    stringsAsFactors = FALSE
  )
}
# Las primeras areas, en el orden del INEGI. La decimosexta es el Estado de Mexico, con otro nombre
areas <- c(
  "Nacional", "Aguascalientes", "Baja California", "Baja California Sur", "Campeche", "Coahuila de Zaragoza", "Colima",
  "Chiapas", "Chihuahua", "Distrito Federal", "Durango", "Guanajuato", "Guerrero", "Hidalgo", "Jalisco",
  "Ciudad de M\u00e9xico", "Michoac\u00e1n de Ocampo"
)

# Edicion de 2012 ----------------------------------------------------------------------------------

cultivos <- function(entidades, cultivo, variables, estimaciones, coeficientes) {
  juntas <- indicadores(estimaciones, coeficientes)
  data.frame(
    ENTIDAD = rep(entidades, length(variables)),
    CULTIVO = paste(rep(variables, each = length(entidades)), "de", cultivo),
    ESTIMACION = cifra(juntas$estimacion, 2), LIMITE_DE_CONFIANZA_INFERIOR = cifra(juntas$inferior, 2),
    LIMITE_DE_CONFIANZA_SUPERIOR = cifra(juntas$superior, 2), COEFICIENTE_DE_VARIACION = cifra(juntas$coeficiente, 2),
    ESTATUS = definitivas, stringsAsFactors = FALSE
  )
}
de_2012 <- c("Colima", "Jalisco", "Sinaloa", "Puebla", "Oaxaca", "Veracruz de Ignacio de la Llave", "Distrito Federal")
agricola_12 <- cultivos(
  de_2012, "Ma\u00edz", c("Superficie sembrada", "Superficie cosechada", "Producci\u00f3n"),
  c(1:7 * 1000, 1:7 * 900, 1:7 * 2500), rep(c(5, 10, 15, 25, 30, 35, 40), 3)
)
# Lo que la informacion no alcanza para estimar
agricola_12[c(16, 21), 3:6] <- "0"
agricola_12 <- con_errores(agricola_12, 2012, "agricola_ent_estimacion")

bovinos <- (17:1) * 1000
pecuaria_12 <- ancha(areas, list(
  IV22 = bovinos, IV22_2_4 = bovinos / 100, IV26 = c(500, rep(0, 16)), IV26_1_4 = bovinos / 100
))
# Los porcinos solo son del pais y de la capital
pecuaria_12$IV26[pecuaria_12$ENTIDAD != "Nacional"] <- ""
pecuaria_12$IV26[pecuaria_12$ENTIDAD == "Distrito Federal"] <- "0"
pecuaria_12 <- con_errores(pecuaria_12, 2012, "pecuaria_ent_estimacion")

porcentajes_12 <- ancha(NULL, list(VI41_1 = 25.5, V39_TRIL_NO_ESPECIFICADO = 1.25), 8)
porcentajes_12$V39_TRIL_NO_ESPECIFICADO <- c("1.25", rep("0", 3))
porcentajes_12 <- con_errores(porcentajes_12, 2012, "agropecuaria_nac_porcentaje")

en_2012 <- "ena_bienal_2012/conjunto_de_datos/tr_"
zip_de("ena_bienal_2012_csv.zip", stats::setNames(
  list(
    agricola_12, pecuaria_12, porcentajes_12,
    diccionario(c("ENTIDAD", "CULTIVO"), c("Nombre de la entidad.", "Variable y cultivo.")),
    diccionario(c("TIPO_DE_DATO", "IV22"), c("Es la presentaci\u00f3n de la informaci\u00f3n.", "Total de bovinos")),
    "Metadatos"
  ),
  c(
    paste0(en_2012, c("agricola_ent_estimacion.csv", "pecuaria_ent_estimacion.csv", "agropecuaria_nac_porcentaje.csv")),
    paste0(
      "ena_bienal_2012/diccionario_de_datos/diccionario_de_datos_tr_",
      c("agricola_ent_estimacion.csv", "pecuaria_ent_estimacion.csv")
    ),
    "ena_bienal_2012/metadatos/metadatos_ena.txt"
  )
))

# Edicion de 2014 ----------------------------------------------------------------------------------

de_2014 <- c("Colima", "Jalisco", "Morelos", "Puebla", "M\u00e9xico")
cana <- "Ca\u00f1a de az\u00facar"
sembrada <- indicadores(1:5 * 1000 + 0.126, c(5, 10, 15, 20, 31))
producida <- indicadores(1:5 * 7000 + 0.126, c(6, 11, 16, 21, 32))
agricola_14 <- cultivos(
  de_2014, cana, c("Superficie sembrada", "Producci\u00f3n"), c(sembrada$estimacion, producida$estimacion),
  c(sembrada$coeficiente, producida$coeficiente)
)
# La estimacion esta vacia, y los limites solo tienen un decimal
agricola_14$ESTIMACION <- ""
for (columna in c("LIMITE_DE_CONFIANZA_INFERIOR", "LIMITE_DE_CONFIANZA_SUPERIOR")) {
  agricola_14[[columna]] <- cifra(as.numeric(agricola_14[[columna]]), 1)
}
agricola_14[9, 4:6] <- "0"
producida[4, ] <- NA
agricola_14 <- con_errores(agricola_14, 2014, "agricola_entidad")
libro_de("ena14_ipagri02.xlsx", list(ena14_ipagri02 = hoja_precision(
  c("Superficie sembrada", "Producci\u00f3n"), data.frame(c("Col.", "Jal.", "Mor.", "Pue.", "Mex."), cana, cana),
  list(sembrada, producida), con_error = FALSE, notas = "Nota: Muestra."
)))

personas_14 <- ancha(NULL, list(SE113_4 = 33.1, SD118_7_1_2 = 100, SD121_2_1_R5 = 45.1, SD115_01_1 = 60), 6)
personas_14 <- con_errores(personas_14, 2014, "agropecuaria_nacional")
ganado_14 <- con_errores(
  ancha(areas, list(CB114_1 = bovinos, CB131_3_1_1 = bovinos / 10, CB131_NO_CLAS = bovinos / 20)),
  2014, "pecuaria_entidad"
)
por_calidad <- "Existencias sin clasificar seg\u00fan calidad del ganado"
en_2014 <- "ena_bienal_2014/conjunto_de_datos/tr_"
zip_de("ena_bienal_2014_csv.zip", stats::setNames(
  list(
    agricola_14, personas_14, ganado_14,
    diccionario(c("ENTIDAD", "ESTIMACION"), c("Nombre de la entidad.", "Valor estimado.")),
    # Las descripciones de los no clasificados estan en la columna de otra
    diccionario(
      c("TIPO_DE_DATO", "CB114_1", "CB131_3_1_1", "CB131_NO_CLAS"),
      c("Es la presentaci\u00f3n de la informaci\u00f3n.", "Menores de un a\u00f1o", "Raza no especificada", por_calidad)
    )
  ),
  c(
    paste0(en_2014, c("agricola_entidad.csv", "agropecuaria_nacional.csv", "pecuaria_entidad.csv")),
    paste0(
      "ena_bienal_2014/diccionario_de_datos/diccionario_de_datos_tr_", c("agricola_entidad.csv", "pecuaria_entidad.csv")
    )
  )
))

# Edicion de 2017 ----------------------------------------------------------------------------------

# Filas de un cuadro en el CSV: los renglones, con sus etiquetas, por las columnas del cuadro
cuadro_17 <- function(clave, etiquetas, columnas, cifras) {
  agrupaciones <- as.data.frame(matrix("", nrow(etiquetas) * length(columnas), 5))
  names(agrupaciones) <- paste0("AGRUPACION", 1:5)
  for (j in seq_along(etiquetas)) agrupaciones[[j]] <- rep(etiquetas[[j]], each = length(columnas))
  estimaciones <- as.vector(t(vapply(cifras, function(una) una$estimacion, numeric(nrow(etiquetas)))))
  data.frame(
    agrupaciones, DESCRIPCION = rep(columnas, nrow(etiquetas)),
    VALOR = ifelse(is.na(estimaciones), "", cifra(estimaciones, 13)), TABULADO = clave, ESTATUS = definitivas,
    stringsAsFactors = FALSE
  )
}
pais_mayusculas <- "ESTADOS UNIDOS MEXICANOS"
edades <- c(pais_mayusculas, "Menores de un a\u00f1o", "De uno a dos a\u00f1os", "M\u00e1s de dos a\u00f1os")
cria01 <- list(indicadores(c(9000, 2500.5, 3000.25, 3499.25), c(1.5, 22, 35, 5)))
libro_de("ena17_ipcria01.xlsx", list("ena17_ipcr\u00eda01" = hoja_precision(
  "N\u00famero de cabezas", data.frame(edades), cria01, notas = c("Nota: Muestra.", "FUENTE: INEGI.")
)))

lugares <- c(pais_mayusculas, "Colima", "Jalisco", "Resto de entidades")
ent_cria02 <- list(
  indicadores(c(9000, 1000, 5000, 3000), c(1.5, 12, 8, 4)), indicadores(c(900, 100, 0, 800), c(3, 32, 0, 6))
)
# Una cifra sin dato en el tabulado de precision
ent_cria02[[2]][3, 2:5] <- NA
libro_de("ena17_ent_ipcria02.xlsx", list(ena17_ent_ipcria02 = hoja_precision(
  c("Total de bovinos", "Vacas"), data.frame(lugares), ent_cria02
)))

# Por entidad y cultivo, con un renglon sin cifras para cada entidad en el tabulado
renglones <- data.frame(
  entidad = rep(c("Oaxaca", "Veracruz de Ignacio de la Llave"), c(3, 2)),
  grupo = c(rep("Perennes", 3), rep("Anuales", 2)),
  cultivo = c("Caf\u00e9", "Maguey mezcalero", "Mango", "Frijol", "Ma\u00edz blanco"), stringsAsFactors = FALSE
)
sembrada_17 <- indicadores(c(15000, 540, 2000, 800, 60000), c(9.7, 2.5, 14, 25, 30.5))
producida_17 <- indicadores(c(18000, 7000, 21000, 45.5, 150000), c(12, 9, 40, 18, 33))
# El cafe lleva los indicadores del maguey, y el frijol, un coeficiente que es la cifra
errada_17 <- sembrada_17
errada_17[1, 2:5] <- sembrada_17[2, 2:5]
copiada_17 <- producida_17
copiada_17[4, "coeficiente"] <- 45.5
con_titulos <- function(datos) datos[c(NA, 1:3, NA, 4:5), ]
libro_de("ena17_ent_ipagri03.xlsx", list(ena17_ent_ipagri03 = hoja_precision(
  c("Superficie sembrada", "Producci\u00f3n"),
  data.frame(
    c(rep("20 Oax", 4), rep("30 Ver", 3)), con_titulos(renglones)$cultivo,
    c("Oaxaca", renglones$cultivo[1:3], "Veracruz de Ignacio de la Llave", renglones$cultivo[4:5])
  ),
  list(con_titulos(errada_17), con_titulos(copiada_17)), notas = "Nota: Muestra."
)))

# El cuadro municipal: el pais, dos entidades y cuatro municipios, con dos cultivos cada uno
municipal <- data.frame(
  entidad = c("", "Aguascalientes", rep("Aguascalientes", 2), "Coahuila", rep("Coahuila", 2)),
  municipio = c("", "", "Aguascalientes", "Pabell\u00f3n de Arteaga", "", "Cuatro Ci\u00e9negas", "San Juan de Sabinas"),
  en_excel = c(
    NA, NA, "001 Aguascalientes", "006 Pabell\u00f3n de Artea ...", NA, "007 Cuatro Ci\u00e9negas", "033 San Juan de Sabin ..."
  ),
  clave = c("00 Nal", rep("01 Ags", 3), rep("05 Coah", 3)), stringsAsFactors = FALSE
)
municipal <- municipal[rep(seq_len(nrow(municipal)), each = 2), ]
municipal$cultivo <- rep(c("Jitomate (tomate rojo)", "Pepino"), 7)
cosecha <- indicadores(c(100, 50, 40, 20, 30, 5, 10, 15, 60, 30, 25, 10, 35, 20), 0)
mun_agri13 <- cuadro_17(
  "ena17_mun_agri13",
  data.frame("Estados Unidos Mexicanos", municipal$entidad, municipal$municipio, "Anuales", municipal$cultivo),
  c("Producci\u00f3n obtenida-Toneladas", "Producci\u00f3n obtenida-N\u00famero de macetas"),
  list(cosecha, indicadores(rep(0, 14), 0))
)
libro_de("ena17_mun_agri13.xlsx", list(ena17_mun_agri13 = rbind(
  "INEGI. Encuesta Nacional Agropecuaria 2017", NA, NA, NA, NA,
  c("Entidad", "Municipio", "Cultivo", "\u00c1rea", "Toneladas"),
  as.matrix(data.frame(
    municipal$clave, municipal$en_excel, paste0(1:2, ") ", municipal$cultivo), municipal$cultivo,
    exacto(cosecha$estimacion)
  ))
)))

soci01 <- cuadro_17(
  "ena17_soci01", data.frame(pais_mayusculas, c("", "Colima")), c("Total de residentes", "Productora o\nproductor"),
  list(indicadores(c(100, 100), 0), indicadores(c(26.5, 30.25), 0))
)
for01 <- data.frame(
  AGRUPACION1 = rep(c("Chihuahua", "Michoac\u00e1n de Ocampo"), each = 2), AGRUPACION2 = c("", "Persona f\u00edsica"),
  DESCRIPCION = "Unidades de producci\u00f3n forestal-N\u00famero", VALOR = c("400", "300", "250", "200"),
  TABULADO = "ena17_for01", ESTATUS = definitivas, stringsAsFactors = FALSE
)
zip_de("ena_bienal_2017_csv.zip", list(
  "conjunto_de_datos/tr_ena_agropecuario_2017.csv" = rbind(
    cuadro_17("ena17_cr\u00eda01", data.frame(pais_mayusculas, c("", edades[-1])), "N\u00famero de cabezas", cria01),
    cuadro_17(
      "ena17_ent_cria02 ", data.frame(pais_mayusculas, c("", lugares[-1])), c("Total de bovinos", "Vacas"), ent_cria02
    ),
    cuadro_17(
      "ena17_ent_agri03", renglones, c("Superficie sembrada", "Producci\u00f3n"), list(sembrada_17, producida_17)
    ),
    soci01, mun_agri13
  ),
  "conjunto_de_datos/tr_ena_forestal_2017.csv" = for01, "metadatos/metadatos_ena_agropecuario_2017.txt" = "Metadatos"
))

# Edicion de 2019 ----------------------------------------------------------------------------------

# Filas de un cuadro en el CSV, que redondea a cuatro decimales y escribe con un espacio los nombres de
# dos columnas
cuadro_19 <- function(tabla, areas, variables, denominaciones, estimaciones, unidad) {
  datos <- data.frame(
    AREA_GEOGRAFICA = areas, TEMA = "Tema", SUBTEMA = valor_filtro(2019, tabla, "SUBTEMA"), VARIABLE = variables,
    DENOMINACION = denominaciones, VALOR = cifra(estimaciones), UNIDAD_MEDIDA = unidad, stringsAsFactors = FALSE
  )
  datos <- con_errores(datos, 2019, tabla)
  names(datos)[c(1, 6)] <- c("AREA_GEOGRAFICA ", "VALOR ")
  datos
}
grupos <- c(
  "Total", "Menores de 18 a\u00f1os", "De 18 a 25 a\u00f1os", "De 26 a 45 a\u00f1os", "De 46 a 60 a\u00f1os", "De 61 a 75 a\u00f1os",
  "De 76 a 85 a\u00f1os", "Mayores de 85 a\u00f1os", "Edad no especificada"
)
hombres <- c(80, 99.5, 87.25, 85, 84, 81, 79, 74, 0)
sin_sexo <- c(0.0005, rep(0, 7), 100)
mujeres <- 100 - hombres - sin_sexo
por_sexo <- list(
  indicadores(rep(100, 9), 0), indicadores(hombres, c(rep(2, 8), 0)), indicadores(mujeres, c(rep(31, 8), 0)),
  indicadores(sin_sexo, 0)
)
libro_de("ena19_nac_ipsoci01.xlsx", list(ena19_nac_ipsoci01 = hoja_precision(
  c("Total", "Hombre", "Mujer", "No especificado"), data.frame(c("Estados Unidos Mexicanos", grupos[-1])), por_sexo
)))
nac_soci01 <- cuadro_19(
  "nac_soci01", "Nacional", c("Sexo Hombre", "Sexo Mujer", "Sexo No especificado"), rep(grupos, each = 3),
  as.vector(rbind(hombres, mujeres, sin_sexo)), "Porcentaje"
)

estados_19 <- c("Nacional", "Coahuila de Zaragoza", "M\u00e9xico", "Estado de M\u00e9xico", "Veracruz ")
rangos <- c("Menores de un a\u00f1o", "De uno a dos a\u00f1os", "M\u00e1s de dos a tres a\u00f1os", "M\u00e1s de tres a\u00f1os")
por_rango <- lapply(1:4, function(i) indicadores(c(5000, 1000, 1500, 500, 2000) * i + 0.12345, c(2, 25, 30, 12, 8)))
libro_de("ena19_ent_ipcria01.xlsx", list(ena19_ent_ipcria01 = hoja_precision(
  c("Total de bovinos", rangos), data.frame(estados_19),
  c(list(indicadores(c(5e4, 1e4, 15000, 5000, 2e4), 2)), por_rango)
)))
ent_cria01 <- cuadro_19(
  "ent_cria01", rep(estados_19, each = 4), paste("Rangos de edad", rangos), "Existencias de ganado bovino",
  as.vector(t(vapply(por_rango, function(uno) uno$estimacion, numeric(5)))), "Cabezas"
)
nac_cria12 <- cuadro_19(
  "nac_cria12", "Nacional", c("Gallos", "Gallinas"), "Existencias de aves", c(100, 2500), "Cabezas"
)
zip_de("ena_bienal_2019_csv.zip", list(
  "conjunto_de_datos/tr_ena_agropecuario_2019.csv" = rbind(nac_soci01, ent_cria01, nac_cria12),
  "metadatos/metadatos_ena_agropecuario_2019.txt" = "Metadatos"
))

# Edicion de 2025 ----------------------------------------------------------------------------------

nombres_25 <- c("00" = "Estados Unidos Mexicanos", "25" = "Sinaloa", "26" = "Sonora")
filas_25 <- function(clave, variable, nombre, unidad, cultivo, valor, tematica) {
  data.frame(
    CVEGEO = clave, CVE_ENT = clave, NOM_ENT = unname(nombres_25[clave]), NEM_VAR = variable, VARIABLE = nombre,
    UNID_MED = unidad, NOM_CULT = cultivo, VALOR = valor, TEMATICA = tematica, stringsAsFactors = FALSE
  )
}
largo <- function(x) formatC(x, format = "f", digits = 12)

# Cultivos: el pais y dos entidades. El Excel redondea menos que el CSV
en_agr01 <- data.frame(
  clave = c("00", "00", "00", "25", "25", "26"), abreviatura = c(rep("00 EUM", 3), "25 Sin", "25 Sin", "26 Son"),
  cultivo = c("Frijol", "Ma\u00edz grano blanco", "Trigo grano", "Frijol", "Ma\u00edz grano blanco", "Trigo grano"),
  stringsAsFactors = FALSE
)
sembrada_25 <- c(1500000.123456, 6400000.654321, 700000.111111, 75000.222222, 420000.333333, 270000.444444)
por_variable <- list(
  indicadores(sembrada_25, c(5, 4, 8, 18.1, 19.9, 20)), indicadores(sembrada_25 * 0.95, c(5, 4, 8, 18.2, 20.1, 29.9)),
  indicadores(sembrada_25 * 3.123, c(6, 7, 9, 30, 46.6, 31))
)
titulos_25 <- c("Superficie sembrada", "Superficie cosechada", "Producci\u00f3n")
libro_2025(
  "agr01", titulos_25, en_agr01[c("abreviatura", "cultivo", "cultivo")], por_variable,
  notas = c(
    "Las estimaciones que aparecen en este cuadro est\u00e1n coloreadas de acuerdo con su nivel de precisi\u00f3n.",
    "Nota 1: Muestra con datos inventados.", "Fuente: INEGI."
  )
)
agr01 <- do.call(rbind, lapply(1:3, function(i) {
  filas_25(
    en_agr01$clave, c("SUPSEM_AGCA", "SUPCOS_AGCA", "TON_AGCA")[i], titulos_25[i],
    if (i < 3) "Hect\u00e1reas" else "Toneladas", en_agr01$cultivo, largo(por_variable[[i]]$estimacion),
    "Tipo de indicador"
  )
}))

funcion <- "Funci\u00f3n zoot\u00e9cnica y producci\u00f3n de leche"
bovinos_25 <- indicadores(c(24000000.123456, 11000000.234567, 7000000.345678), c(5, 6, 31))
sistema <- indicadores(c(24000000.123456, 14000000.456789, 10000000.567891), c(5, 8, 24))
libro_2025("gan02", "Cabezas", c("Estados Unidos Mexicanos", "Vacas", "Vacas solo para cr\u00eda"), list(bovinos_25))
libro_2025("gan05", "Cabezas", c("Estados Unidos Mexicanos", "Libre pastoreo", "Pastoreo controlado"), list(sistema))
por_entidad <- indicadores(c(24000000.123456, 1500000.5, 900000.25), c(5, 12, 33))
libro_2025("gan02b", "Cabezas", unname(nombres_25), list(por_entidad))
ganado_25 <- rbind(
  filas_25(
    "00", c("BOV_TOT", "TOTAL_VACAS", "EX_VAC_SCB"),
    c("Existencias de bovinos, total", "Existencias de vacas", "Vacas solo para cr\u00eda"), "Cabezas", "No aplica",
    largo(bovinos_25$estimacion), funcion
  ),
  filas_25(
    "00", c("BV_PAST_LIBR", "BV_PAST_CONTR"), c("Bovinos en libre pastoreo", "Bovinos en pastoreo controlado"), "Cabezas",
    "No aplica", largo(sistema$estimacion[-1]), "Sistemas de producci\u00f3n y calidad del ganado"
  )
)
# Todas llevan la clave del pais: la entidad es la que dice el nombre de la variable
de_aves <- valor_filtro(2025, "gan19b", "NEM_VAR")
entidades <- sub("^EXIST_AVES_?", "", de_aves)
aves_25 <- filas_25(
  "00", c(de_aves, "EXIST_GALLO"), paste("Aves de corral", c(entidades, "gallos")), "Cabezas", "No aplica",
  largo(c(30000, seq_along(entidades[-1]) * 100, 250)), "Funci\u00f3n Zoot\u00e9cnica"
)
# La cifra que es 0 en el CSV es la que publica el tabulado
suyo <- as.numeric(correcciones$correcto[correcciones$year == 2025 & correcciones$tabla == "soc01"])
edades_25 <- indicadores(c(100, suyo, 40.123456, 59.864423), c(0, 55, 6, 3))
libro_2025(
  "soc01", "Personas productoras",
  c("Estados Unidos Mexicanos", "Hasta 18 a\u00f1os", "De 19 a 30 a\u00f1os", "De 31 a 45 a\u00f1os"), list(edades_25)
)
soc01 <- filas_25(
  "00", c("PFISIC_PROD", "PROD_MENOR", "PROD_18_30", "PROD_31_45"),
  c("Total", "Hasta 18 a\u00f1os", "De 19 a 30", "De 31 a 45"), "Porcentaje", "No aplica", largo(edades_25$estimacion), "Edad"
)
zip_de("conjunto_de_datos_ena_2025_csv.zip", list(
  "conjunto_de_datos/tr_ena_2025.csv" = rbind(
    agr01, ganado_25, aves_25, con_errores(soc01, 2025, "soc01")
  ),
  "diccionario_de_datos/diccionario_de_datos_tr_ena_2025.csv" = diccionario("NEM_VAR", "Nombre de la variable"),
  "metadatos/metadatos_ena_2025.txt" = "Metadatos"
), bom = FALSE)

archivos <- list.files(destino, full.names = TRUE)
message(length(archivos), " archivos, ", round(sum(file.size(archivos)) / 1024), " KB")
