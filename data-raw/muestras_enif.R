# Genera los archivos de muestra con los que se prueba enif() sin conexion
# (tests/testthat/fixtures/enif).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_enif.R
#
# Los datos son inventados. Imitan la forma de los cinco zip de la ENIF (2012, 2015, 2018,
# 2021 y 2024), que se leyeron completos el 28 de diciembre de 2026: los nombres de los
# archivos y de las columnas, y el orden de estas, son los del INEGI (la persona elegida
# lleva solo unas cuantas). Cada muestra se llama como el zip que imita. Lo que cambia entre
# ediciones:
#
#   Formato     DBF hasta 2018 y CSV desde 2021, en ASCII y con comillas en todo, salvo en
#               los factores.
#   Archivos    La persona elegida viene en dos en 2012, en distinto orden; en tres en 2015
#               y en dos en 2018. Los hogares tienen el suyo desde 2021.
#   Llaves      CONTROL y VIV_SEL (2012), UPM y VIV_SEL (2015 y 2018) o FOLIO y VIV_SEL,
#               con HOGAR y N_REN. El renglon de la persona elegida es R_SEL hasta 2015. En
#               2024, ademas, cada llave en una sola columna.
#   Entidad     ENT, solo en las viviendas de 2024.
#   Factores    Texto en 2015. Su nombre cambia con la edicion y con la tabla. En los
#               residentes de 2012, el de la persona es cero si no fue la elegida.
#   Persona     En 2012, su cuestionario no trae el sexo ni la edad. En 2024, la edad se
#               llama EDAD_V.
#   Escolaridad En los residentes de 2021 y 2024, solo la de la jefa o el jefe del hogar.
#   Texto       Respuestas abiertas en 2015, en la pagina de codigos 1252.
#
# En todas hay tres viviendas (dos de la Ciudad de Mexico, con el mismo CONTROL o la misma
# UPM, y una de Jalisco), cuatro hogares y ocho residentes. En cada hogar se elige a una
# persona de 18 a 70 años y, desde 2021, de 18 y mas: un hogar tiene una sola residente, de
# 75 años, y hasta 2018 no tiene a quien elegir.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "enif")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Datos -----------------------------------------------------------------------

personas <- tabla(
  vivienda = c(1, 1, 1, 2, 2, 2, 3, 3),
  hogar = c(1, 1, 1, 1, 1, 2, 1, 1),
  renglon = c(1, 2, 3, 1, 2, 1, 1, 2),
  paren = c("1", "2", "3", "1", "3", "1", "1", "3"),
  sexo = c("1", "2", "2", "2", "1", "2", "1", "2"),
  edad = c(40, 38, 8, 25, 3, 75, 45, 17),
  elegida = c(FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, FALSE)
)
hogares <- unique(personas[c("vivienda", "hogar")])
viviendas <- tabla(vivienda = 1:3)

# Columnas que puede tener una tabla, con el nombre que lleva en cada edicion. `d` son las
# viviendas, los hogares o las personas de la tabla.
columnas <- function(d, year) {
  cual <- d$vivienda
  dos <- function(valor) sprintf("%02d", as.integer(valor))
  factor <- function(valor) if (year == 2015) sprintf("%05d", as.integer(valor)) else as.integer(valor)
  tamano <- c("1", "1", "4")[cual]
  sin_pregunta <- NA_character_
  comunes <- tabla(
    CONTROL = c("090137", "090137", "140254")[cual], UPM = c("0900137", "0900137", "1400254")[cual],
    FOLIO = c("00001", "00002", "00003")[cual], VIV_SEL = c("04", "07", "04")[cual],
    ENT = c("09", "09", "14")[cual], REGION = c("4", "4", "3")[cual], TL = tamano, TLOC = tamano,
    EST_DIS = c("012", "012", "032")[cual], UPM_DIS = c("00009", "00009", "00131")[cual], ESTRATO = c(3L, 3L, 2L)[cual],
    P0_1 = "02", P0_2 = "04", P0_3 = "01", P0_4_1 = "1", P0_4_1A = "2", P0_4_2 = "2", P0_4_2A = sin_pregunta,
    P1_1 = c("03", "03", "02")[cual], P1_2 = c("1", "2", "1")[cual], P1_3 = c(NA, "02", NA)[cual]
  )
  if (year == 2012) comunes$EST_DIS <- substr(comunes$EST_DIS, 2, 3)
  if (year == 2021) comunes$UPM_DIS <- paste0("00", comunes$UPM_DIS)
  comunes$LLAVEVIV <- paste0(comunes$FOLIO, comunes$VIV_SEL)
  comunes$FAC_VIV <- comunes$FACTOR <- factor(100 * cual)
  if (is.null(d$hogar)) {
    return(comunes)
  }
  # Desde 2018, el factor del hogar no siempre es el de su vivienda
  comunes$FAC_HOG <- factor(100 * cual + d$hogar)
  comunes$HOGAR <- if (year %in% c(2015, 2018)) dos(d$hogar) else as.character(d$hogar)
  comunes$LLAVEHOG <- paste0(comunes$LLAVEVIV, comunes$HOGAR)
  comunes$P2_8 <- c("01", "01", "00", "02")[match(paste(cual, d$hogar), c("1 1", "2 1", "2 2", "3 1"))]
  if (is.null(d$renglon)) {
    return(comunes)
  }
  comunes$N_REN <- comunes$R_SEL <- dos(d$renglon)
  comunes$N_INF <- "01"
  comunes$LLAVESDE <- comunes$LLAVEMOD <- paste0(comunes$LLAVEHOG, dos(d$renglon))
  comunes$PAREN <- comunes$P2_3 <- d$paren
  comunes$SEXO <- d$sexo
  comunes$EDAD <- comunes$EDAD_V <- dos(d$edad)
  en_edad <- d$edad >= 18 & d$edad <= if (year <= 2018) 70 else 98
  comunes$CODIGO <- ifelse(!en_edad, NA, ifelse(d$elegida, "1", "2"))
  comunes$INF <- ifelse(d$renglon == 1, "1", NA)
  comunes$FAC_PER <- factor(ifelse(d$elegida & en_edad, 100 * cual + 10 * d$renglon, 0))
  comunes$FAC_ELE <- comunes$FAC_PER
  jefe <- d$renglon == 1
  comunes$NIV <- ifelse(jefe | "del_modulo" %in% names(d), c("08", "03", "03")[cual], NA)
  comunes$GRA <- ifelse(is.na(comunes$NIV), NA, "4")
  # Cada persona tiene su respuesta, para comprobar que las partes se unen por la llave
  quien <- match(paste(cual, d$hogar), c("1 1", "2 1", "2 2", "3 1"))
  comunes$TOT_PER <- c("03", "02", "01", "02")[quien]
  comunes$P3_1 <- comunes$P3_1A <- c("5", "1", "3", "2")[quien]
  comunes$P3_1_1 <- c("08", "03", "03", "03")[quien]
  comunes$P3_1_2 <- "4"
  cuenta <- c("1", "2", "2", "1")[quien]
  comunes$P5_3 <- comunes$P5_4 <- comunes$P5_4_1 <- comunes$P5_9_1 <- cuenta
  comunes$P5_4_2 <- comunes$P5_9_2 <- "2"
  comunes$P6_4 <- comunes$P6_2_1 <- comunes$P6_8_1 <- c("2", "1", "2", "2")[quien]
  comunes$P6_6A <- c("EMPE\u00d1AR\u00cdA LA TELEVISI\u00d3N", NA, NA, "LE PEDIR\u00cdA A SU T\u00cdO")[quien]
  comunes$P7_1 <- comunes$P7_1_1 <- comunes$P8_1 <- c("1", "2", "9", "2")[quien]
  comunes$P8_2 <- "2"
  comunes$P9_1 <- c("2", "1", "2", "1")[quien]
  comunes$P10_1 <- comunes$P10_12_1C <- c("4", "3", "2", "1")[quien]
  comunes$P12_5_6A <- c(NA, "S\u00d3LO CON SU ESPOSO", NA, NA)[quien]
  comunes$NCONDAC <- "1"
  comunes
}

# Archivos de cada edicion, con sus columnas en el orden del INEGI ---------------------

partir <- function(texto) strsplit(texto, " +")[[1]]
# El cuestionario de la persona elegida
elegidas <- function(year, orden = NULL) {
  cuales <- personas[personas$elegida & (year >= 2021 | personas$edad <= 70), ]
  cuales$del_modulo <- TRUE
  if (is.null(orden)) cuales else cuales[orden, ]
}
diseno_2012 <- "TL EST_DIS UPM_DIS FAC_VIV"
diseno_2015 <- "TLOC EST_DIS UPM_DIS FACTOR"
persona_2015 <- paste(diseno_2015, "SEXO EDAD FAC_PER")
diseno_2018 <- "REGION TLOC EST_DIS UPM_DIS"
diseno_2021 <- "TLOC REGION EST_DIS UPM_DIS"
visitas <- "P0_1 P0_2 P0_3 P0_4_1 P0_4_1A P0_4_2 P0_4_2A P1_1 P1_2 P1_3"
ediciones <- list(
  "2012" = list(
    stvivienda_e2.dbf = list(viviendas, paste("CONTROL VIV_SEL P1_1 P1_2 P1_3", diseno_2012, "ESTRATO")),
    stsdem_e2.dbf = list(personas, paste("CONTROL VIV_SEL HOGAR N_REN SEXO EDAD CODIGO", diseno_2012, "FAC_PER ESTRATO")),
    stmodulo1_e2.dbf = list(elegidas(2012), paste(
      "CONTROL VIV_SEL HOGAR N_INF R_SEL TOT_PER P3_1 NIV GRA P5_3 P6_4", diseno_2012, "FAC_PER ESTRATO NCONDAC"
    )),
    stmodulo2_e2.dbf = list(elegidas(2012, c(3, 1, 2)), paste(
      "CONTROL VIV_SEL HOGAR N_INF R_SEL P7_1 P8_1 P9_1 P10_12_1C", diseno_2012, "FAC_PER ESTRATO"
    ))
  ),
  "2015" = list(
    tvivienda.DBF = list(viviendas, paste("UPM VIV_SEL P1_1 P1_2 P1_3", diseno_2015)),
    tsdem.DBF = list(personas, paste("UPM VIV_SEL HOGAR N_REN SEXO EDAD", diseno_2015)),
    tmodulo1.DBF = list(elegidas(2015), paste("UPM VIV_SEL HOGAR R_SEL P3_1 NIV GRA P5_4 P6_4", persona_2015)),
    tmodulo2.DBF = list(elegidas(2015), paste("UPM VIV_SEL HOGAR R_SEL P6_6A P7_1 P8_1", persona_2015)),
    tmodulo3.DBF = list(elegidas(2015), paste("UPM VIV_SEL HOGAR R_SEL P10_1 P12_5_6A", persona_2015))
  ),
  "2018" = list(
    tvivienda.dbf = list(viviendas, paste("UPM VIV_SEL P1_1 P1_2 P1_3", diseno_2018, "FAC_VIV")),
    tsdem.dbf = list(personas, paste("UPM VIV_SEL HOGAR N_REN SEXO EDAD CODIGO INF", diseno_2018, "FAC_HOG")),
    tmodulo.dbf = list(elegidas(2018), paste(
      "UPM VIV_SEL HOGAR N_REN P3_1 NIV GRA P5_9_1 P5_9_2 P6_8_1 EDAD SEXO", diseno_2018, "FAC_PER"
    )),
    tmodulo2.dbf = list(elegidas(2018), paste(
      "UPM VIV_SEL HOGAR N_REN P7_1_1 P8_1 P8_2 P9_1 EDAD SEXO", diseno_2018, "FAC_PER"
    ))
  ),
  "2021" = list(
    TVIVIENDA.csv = list(viviendas, paste("FOLIO VIV_SEL", visitas, diseno_2021, "FAC_VIV")),
    THOGAR.csv = list(hogares, "FOLIO VIV_SEL HOGAR P2_8 EST_DIS UPM_DIS FAC_HOG"),
    TSDEM.csv = list(personas, paste("FOLIO VIV_SEL HOGAR N_REN P2_3 SEXO EDAD NIV GRA", diseno_2021, "FAC_HOG")),
    TMODULO.csv = list(elegidas(2021), paste(
      "FOLIO VIV_SEL HOGAR N_REN P3_1_1 P3_1_2 P5_4_1 P5_4_2 P6_2_1 P8_1 P8_2 P9_1 TLOC REGION SEXO EDAD",
      "EST_DIS UPM_DIS FAC_ELE"
    ))
  ),
  "2024" = list(
    TVIVIENDA.csv = list(viviendas, paste("LLAVEVIV", visitas, "FOLIO VIV_SEL ENT", diseno_2021, "FAC_VIV")),
    THOGAR.csv = list(hogares, "LLAVEHOG LLAVEVIV P2_8 FOLIO VIV_SEL HOGAR EST_DIS UPM_DIS FAC_HOG"),
    TSDEM.csv = list(personas, paste(
      "LLAVESDE LLAVEVIV LLAVEHOG PAREN SEXO EDAD NIV GRA FOLIO VIV_SEL HOGAR N_REN", diseno_2021, "FAC_HOG"
    )),
    TMODULO.csv = list(elegidas(2024), paste(
      "LLAVEMOD LLAVEVIV LLAVEHOG EDAD_V NIV GRA P3_1A P5_4_1 P5_4_2 P6_2_1 P8_1 P9_1 FOLIO VIV_SEL HOGAR N_REN SEXO",
      diseno_2021, "FAC_PER"
    ))
  )
)

# Escritura ------------------------------------------------------------------------

# Los DBF declaran la pagina de codigos 1252.
escribir_dbf <- function(datos) {
  textos <- vapply(datos, is.character, logical(1))
  datos[textos] <- lapply(datos[textos], iconv, from = "UTF-8", to = "CP1252")
  archivo <- tempfile(fileext = ".dbf")
  foreign::write.dbf(datos, archivo)
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  bytes[30] <- as.raw(0x03)
  writeBin(bytes, archivo)
  archivo
}

# Los CSV llevan comillas en todo, tambien en las celdas vacias, salvo en los numeros.
escribir_csv <- function(datos) {
  textos <- vapply(datos, is.character, logical(1))
  datos[textos] <- lapply(datos[textos], function(valores) ifelse(is.na(valores), "", valores))
  archivo <- tempfile(fileext = ".csv")
  texto <- utils::capture.output(utils::write.csv(datos, row.names = FALSE))
  writeBin(charToRaw(paste0(paste(texto, collapse = "\r\n"), "\r\n")), archivo)
  archivo
}

for (year in names(ediciones)) {
  binarios <- vapply(ediciones[[year]], function(archivo) {
    datos <- columnas(archivo[[1]], as.integer(year))
    pedidas <- partir(archivo[[2]])
    faltan <- setdiff(pedidas, names(datos))
    if (length(faltan) > 0) stop("La muestra de ", year, " no tiene ", paste(faltan, collapse = ", "))
    if (year >= "2021") escribir_csv(datos[pedidas]) else escribir_dbf(datos[pedidas])
  }, character(1))
  escribir_zip(
    if (year == "2012") "bases_enif2012_dbf.zip" else paste0("enif_", year, "_bd_", if (year >= "2021") "csv" else "dbf", ".zip"),
    tablas = list(), binarios = binarios
  )
}
message("Escritos ", length(list.files(destino)), " archivos en ", destino)
