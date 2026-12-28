# Genera los archivos de muestra con los que se prueba enadid() sin conexion
# (tests/testthat/fixtures/enadid).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_enadid.R
#
# Los datos son inventados. Imitan la forma de los seis zip de la ENADID (1992, 1997,
# 2009, 2014, 2018 y 2023), que se leyeron completos el 28 de diciembre de 2026: los
# nombres de los archivos, de las carpetas y de las columnas, y el orden de estas, son
# los del INEGI (cada tabla lleva solo unas cuantas). Cada muestra se llama como el zip
# que imita. Lo que cambia entre ediciones:
#
#   Formato     DBF, salvo en 2023, que es CSV en UTF-8, con los nombres de columna en
#               minusculas y una nota del INEGI en un archivo de texto.
#   Viviendas   Hasta 2009 vienen en el archivo de los hogares, con sus datos solo en el
#               primer hogar de cada una.
#   Mujeres     En dos archivos en todas; en 2009, 2018 y 2023, en distinto orden.
#   Llaves      IENT, CONTROL e IVIV (1992); ENT, UPM y F_VIV (1997); CONTROL y VIV_SEL
#               (2009 y 2014), y UPM y VIV_SEL (2018 y 2023), con HOGAR y un numero.
#   Entidad     IENT en 1992 y ENT en las demas.
#   Factores    Texto en 1992 y 1997. Su nombre cambia con la edicion y con la tabla.
#   Texto       Respuestas abiertas en 1992 y 1997, en la pagina de codigos de DOS 850,
#               que el archivo no declara.
#   Otros temas Defunciones en 1992 y 1997; penultimo embarazo, historia anticonceptiva e
#               historia de uniones en 1997.
#
# En todas hay tres viviendas (dos de la Ciudad de Mexico y una de Jalisco), cuatro
# hogares, ocho residentes, cuatro mujeres de 15 a 54 años, cinco embarazos y tres
# migrantes. El jefe del hogar de Jalisco vive en otro lugar en 1992 y 1997. Los dos
# migrantes de ese hogar llevan el mismo numero en 1992 y 2009, y las dos defunciones de
# un hogar, en 1992.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "enadid")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Datos -----------------------------------------------------------------------

personas <- tabla(
  vivienda = c(1, 1, 1, 2, 2, 2, 3, 3),
  hogar = c(1, 1, 1, 1, 1, 2, 1, 1),
  renglon = c(1, 2, 3, 1, 2, 1, 1, 2),
  paren = c("1", "2", "3", "1", "3", "1", "1", "2"),
  sexo = c("1", "2", "2", "2", "1", "2", "1", "2"),
  edad = c(40, 38, 16, 25, 3, 70, 45, 44)
)
# En 2009, ningun dato se repite entre dos personas que no sean la misma
hogares <- unique(personas[c("vivienda", "hogar")])
mujeres <- personas[personas$sexo == "2" & personas$edad %in% 15:54, ]
de_la_mujer <- function(cuales, ...) cbind(mujeres[cuales, ], ..., row.names = NULL, stringsAsFactors = FALSE)
embarazos <- de_la_mujer(c(1, 1, 3, 4, 4), orden = c(1, 2, 1, 1, 2))
penultimos <- de_la_mujer(c(1, 4), orden = 1)
segmentos <- de_la_mujer(c(1, 1, 3), orden = c(1, 2, 1))
uniones <- de_la_mujer(c(4, 4), orden = c(1, 2))
migrantes <- tabla(vivienda = c(1, 3, 3), hogar = 1, orden = c(1, 1, 2), regreso = c(NA, "01", NA), pais = c("221", "221", "213"))
defunciones <- tabla(vivienda = c(1, 1, 2), hogar = 1, orden = c(1, 2, 1), causa = c("11", "32", "11"))

# Columnas que puede tener una tabla, con el nombre que lleva en cada edicion. `d` son
# las viviendas, los hogares, las personas o lo que sea cada fila.
columnas <- function(d, year) {
  cual <- d$vivienda
  dos <- function(valor) sprintf("%02d", as.integer(valor))
  texto <- year <= 1997
  factor <- function(valor) if (texto) sprintf("%04d", as.integer(valor)) else as.integer(valor)
  entidad <- c("09", "09", "14")[cual]
  control <- switch(as.character(year), "1992" = c("01", "01", "03")[cual], "2009" = paste0(entidad, c("0001", "0001", "0003")[cual]),
                    paste0(entidad, c("00007", "00007", "00003")[cual]))
  vivienda <- c("01", "02", "01")[cual]
  comunes <- tabla(
    IENT = entidad, ENT = entidad, MUN = c("003", "003", "039")[cual], ZONA = c("01", "01", "50")[cual],
    ESTRATO = c("3", "2", "1")[cual], TAM_LOCA = c("4", "4", "1")[cual],
    TLOC = c("1", "1", "4")[cual], TAM_LOC = (if (year == 1997) c("5", "5", "1") else if (year == 2009) c("4", "4", "1") else c("1", "1", "4"))[cual],
    CONTROL = control, UPM = if (year == 1997) paste0("0000", c("07", "07", "03")[cual]) else control,
    IVIV = vivienda, F_VIV = vivienda, VIV_SEL = vivienda,
    UPM_DIS = c("00031", "00031", "00520")[cual], EST_DIS = c("001", "001", "014")[cual], ESTDIS = c("011", "011", "144")[cual],
    LLAVE_VIV = paste0(control, vivienda), T_LOC_UR = c("1", "1", "2")[cual], TLOC_UR = c("1", "1", "2")[cual],
    FENT_MES = "10"
  )
  comunes$FAC_VIV <- comunes$FVIV <- factor(100 * cual + if (year == 2023 && !is.null(d$hogar)) d$hogar else 0)
  # Hasta 2009, los datos de la vivienda vienen solo en su primer hogar
  adicional <- year <= 2009 & !is.null(d$hogar) & if (is.null(d$hogar)) FALSE else d$hogar > 1
  comunes$P1_1 <- ifelse(adicional, NA, if (year >= 2014) c("51", "51", "62")[cual] else c("3", "3", "1")[cual])
  comunes$P1_2 <- ifelse(adicional, NA, c("3", "2", "1")[cual])
  comunes$RESVIV <- ifelse(adicional, NA, c("03", "03", "02")[cual])
  if (is.null(d$hogar)) {
    return(comunes)
  }
  comunes$HOGAR <- as.character(d$hogar)
  comunes$LLAVE_HOG <- paste0(comunes$LLAVE_VIV, d$hogar)
  comunes$FAC_HOG <- comunes$FAC_VIV
  comunes$P2_1 <- comunes$P2_2 <- "1"
  jefes <- personas[personas$renglon == 1, ]
  jefe <- match(paste(cual, d$hogar), paste(jefes$vivienda, jefes$hogar))
  comunes$SEXO_JEFE <- jefes$sexo[jefe]
  comunes$NIV_ESC_JEFE <- "3"
  if (!is.null(d$renglon)) {
    comunes$P3_1 <- comunes$REG_MUJER <- comunes$N_REN <- dos(d$renglon)
    comunes$MODULO <- "01"
    comunes$LLAVE <- comunes$LLAVE_PER <- comunes$LLAVE_MUJ <- paste0(comunes$LLAVE_HOG, dos(d$renglon))
    comunes$SEXO <- d$sexo
    comunes$EDAD <- sprintf("%03d", as.integer(d$edad))
    comunes$EDAD_MUJ <- comunes$EDAD
    comunes$P9_2 <- comunes$P9_2A <- comunes$P5_2 <- comunes$P5_2_1 <- dos(d$edad)
    # El jefe del hogar de Jalisco trabaja en otro lugar
    ausente <- cual == 3 & d$renglon == 1
    if (year == 1992) {
      comunes$P3_5 <- ifelse(ausente, "2", "5")
      comunes$P3_6 <- d$paren
      comunes$P3_7 <- d$sexo
      comunes$P3_8 <- dos(d$edad)
    }
    if (year == 1997) {
      comunes$P3_4 <- d$sexo
      comunes$P3_5 <- dos(d$edad)
      comunes$P3_6 <- ifelse(ausente, "1", "3")
      comunes$P3_7 <- d$paren
    }
    comunes$FMUJ <- comunes$FAC_MUJ <- comunes$FAC_MUJER <- comunes$FAC_PER <- comunes$FAC_MOD <- factor(100 * cual + 10 * d$renglon)
    comunes$IND_MUJ_OK <- 1L
    comunes$P9_1A <- "1"
    abierta <- c("T\u00e9 de ruda y or\u00e9gano", NA, "\u00d3vulos, seg\u00fan la se\u00f1ora", NA)[match(paste(cual, d$renglon), c("1 2", "1 3", "2 1", "3 2"))]
    comunes$P11_12A <- comunes$P8_1_14 <- ifelse(is.na(abierta), "3", "1")
    comunes$P11_12B <- ifelse(is.na(abierta), NA, "01")
    comunes$P11_12C <- toupper(substr(abierta, 1, 20))
    comunes$P12_11D <- toupper(abierta)
    comunes$P8_1_14C <- ifelse(is.na(abierta), NA, "19")
    comunes$P13_1A <- comunes$P13_32A <- comunes$P7_2 <- comunes$P8_21 <- comunes$P7_1 <- "1"
    comunes$P13_1B <- comunes$P13_32B <- "01"
    comunes$P9_10 <- comunes$P9_13 <- comunes$C_USU <- comunes$COND_RELSEX <- "1"
  }
  if (!is.null(d$orden)) {
    numero <- dos(d$orden)
    comunes$RENGLON <- comunes$P9_29 <- comunes$ORDENEMB <- comunes$P14_9 <- numero
    comunes$LLAVE_EMB <- paste0(comunes$LLAVE_MUJ, numero)
    if (!is.null(d$renglon)) {
      comunes$P9_10 <- comunes$P9_13 <- numero
    }
    comunes$P12_18 <- as.character(d$orden)
    comunes$P9_11 <- comunes$P9_14 <- comunes$P5_16 <- comunes$P12_19A1 <- comunes$P14_10A <- "1"
  }
  if (!is.null(d$pais)) {
    # Dos migrantes del mismo hogar llevan el mismo numero en 1992 y en 2009
    repetido <- if (year %in% c(1992, 2009)) 1 else d$orden
    comunes$P7_2 <- comunes$P7_1 <- comunes$N_REN <- dos(repetido)
    comunes$N_MIG <- if (year == 2009) as.character(repetido) else dos(repetido)
    comunes$P7_2A <- comunes$P7_4 <- comunes$P4_4 <- "1"
    comunes$P7_10 <- comunes$P7_7 <- c("33", "33", "44")
    comunes$P4_11R <- comunes$P4_11C <- d$pais
    comunes$LLAVE_MIG <- paste0(comunes$LLAVE_HOG, dos(d$orden))
    comunes$LLAVE_PER <- comunes$LLAVE_MIGR <- ifelse(is.na(d$regreso), NA, paste0(comunes$LLAVE_HOG, d$regreso))
  }
  if (!is.null(d$causa)) {
    # Las dos defunciones de un hogar llevan el mismo numero en 1992
    comunes$P8_2 <- as.character(if (year == 1992) 1 else d$orden)
    comunes$P8_6 <- comunes$P8_6A <- "1"
    comunes$P8_7 <- d$causa
  }
  comunes
}

# Archivos de cada edicion, con sus columnas en el orden del INEGI ---------------------

partir <- function(texto) strsplit(texto, " +")[[1]]
con <- function(antes, texto) partir(paste(antes, texto))
de_1992 <- "IENT ZONA ESTRATO TAM_LOCA CONTROL IVIV HOGAR"
de_1997 <- "ENT MUN ZONA ESTRATO TAM_LOC UPM F_VIV HOGAR"
vuelta <- c(3, 1, 4, 2)
diseno_2014 <- "UPM_DIS EST_DIS ESTRATO"
diseno_2018 <- "ESTRATO EST_DIS UPM_DIS"
viviendas <- tabla(vivienda = 1:3)

# Los de 2018 y 2023 se llaman igual: en 2023 cambian los factores y el formato
recientes <- function(factor_mujer, factor_migrante) {
  list(
    TVivienda = list(viviendas, partir(paste("UPM VIV_SEL LLAVE_VIV ENT TAM_LOC P1_1 P1_2 FAC_VIV T_LOC_UR", diseno_2018))),
    THogar = list(hogares, partir(paste("UPM VIV_SEL HOGAR LLAVE_HOG LLAVE_VIV ENT TAM_LOC FAC_VIV T_LOC_UR SEXO_JEFE", if (factor_mujer == "FAC_MOD") "NIV_ESC_JEFE", diseno_2018))),
    TSdem = list(personas, partir(paste("UPM VIV_SEL HOGAR N_REN LLAVE_PER LLAVE_HOG LLAVE_VIV ENT TAM_LOC SEXO EDAD FAC_VIV T_LOC_UR", diseno_2018))),
    TMujer1 = list(mujeres, partir(paste("UPM VIV_SEL HOGAR N_REN LLAVE_VIV LLAVE_HOG LLAVE_MUJ ENT TAM_LOC P5_2_1 P7_1 P8_1_14 P8_1_14C", factor_mujer, "T_LOC_UR C_USU", diseno_2018))),
    TMujer2 = list(mujeres[vuelta, ], partir(paste("UPM VIV_SEL HOGAR N_REN LLAVE_VIV LLAVE_HOG LLAVE_MUJ ENT TAM_LOC P9_13", factor_mujer, "T_LOC_UR EDAD_MUJ", diseno_2018))),
    TFecHisEmb = list(embarazos, partir(paste("UPM VIV_SEL HOGAR N_REN RENGLON LLAVE_VIV LLAVE_HOG LLAVE_MUJ LLAVE_EMB ENT TAM_LOC FAC_PER ORDENEMB", diseno_2018))),
    TMigrante = list(migrantes, partir(paste("UPM VIV_SEL HOGAR N_REN LLAVE_MIG LLAVE_PER LLAVE_HOG LLAVE_VIV ENT TAM_LOC P4_11C", factor_migrante, "T_LOC_UR", diseno_2018)))
  )
}
ediciones <- list(
  "1992" = list(
    VIVIENDAS_HOGARES = list(hogares, con(de_1992, "FVIV P1_1 P1_2 P2_1")),
    DATOS_GRALES = list(personas, con(de_1992, "FVIV P3_1 P3_5 P3_6 P3_7 P3_8")),
    FECUNDIDAD_1 = list(mujeres, con(de_1992, "REG_MUJER FMUJ P9_1A P9_2")),
    ANTICONCEPCION = list(mujeres, con(de_1992, "REG_MUJER FMUJ P11_12A P11_12B P11_12C")),
    FECUNDIDAD_2 = list(embarazos, con(de_1992, "REG_MUJER FMUJ P9_13 P9_14 P9_29")),
    MIGRACION_INTERNAL = list(migrantes, con(de_1992, "FVIV P7_2 P7_4 P7_10")),
    MORTALIDAD = list(defunciones, con(de_1992, "FVIV P8_2 P8_6 P8_7"))
  ),
  "1997" = list(
    E97VHO = list(hogares, con(de_1997, "FAC_VIV FENT_MES P1_1 P1_2 P2_2")),
    E97DGE = list(personas, con(de_1997, "FAC_VIV P3_1 P3_4 P3_5 P3_6 P3_7")),
    E97CMU = list(mujeres, con(de_1997, "FAC_MUJ P3_1 P9_1A P9_2A P12_11D")),
    E97SMU = list(mujeres, con(de_1997, "FAC_MUJ P3_1 P13_1A P13_1B")),
    E97HEM = list(embarazos, con(de_1997, "FAC_MUJ P3_1 P9_10 P9_11")),
    E97MIN = list(migrantes, con(de_1997, "FAC_VIV P7_1 P7_2A P7_7")),
    E97MOR = list(defunciones, con(de_1997, "FAC_VIV P8_2 P8_6A P8_7")),
    E97SMP = list(penultimos, con(de_1997, "FAC_MUJ P3_1 P13_32A P13_32B")),
    E97ANT = list(segmentos, con(de_1997, "FAC_MUJ P3_1 P12_18 P12_19A1")),
    E97UNI = list(uniones, con(de_1997, "FAC_MUJ P3_1 P14_9 P14_10A"))
  ),
  "2009" = list(
    tr_viv_hog = list(hogares, partir("LLAVE_HOG CONTROL VIV_SEL HOGAR ENT TLOC TAM_LOC P1_1 P1_2 RESVIV UPM_DIS ESTDIS FAC_VIV")),
    tr_sdem = list(personas, partir("LLAVE CONTROL VIV_SEL HOGAR N_REN ENT TAM_LOC SEXO EDAD FAC_VIV")),
    tr_cmu = list(mujeres, partir("LLAVE CONTROL VIV_SEL HOGAR MODULO N_REN ENT TAM_LOC P5_2_1 P7_2 FAC_MUJER IND_MUJ_OK")),
    tr_smi = list(mujeres[vuelta, ], partir("LLAVE CONTROL VIV_SEL HOGAR MODULO N_REN ENT TAM_LOC P5_2_1 P8_21 FAC_MUJER IND_MUJ_OK")),
    tr_fec_hemb = list(embarazos, partir("LLAVE CONTROL VIV_SEL HOGAR MODULO N_REN RENGLON ENT TAM_LOC P5_16 FAC_MUJER ORDENEMB IND_MUJ_OK")),
    tr_migrante = list(migrantes, partir("LLAVE_HOG CONTROL VIV_SEL HOGAR N_MIG ENT P4_4 FAC_VIV"))
  ),
  "2014" = list(
    TVivienda = list(viviendas, partir(paste("CONTROL VIV_SEL ENT TLOC P1_1 P1_2 FAC_VIV", diseno_2014, "LLAVE_VIV"))),
    thogar = list(hogares, partir(paste("CONTROL VIV_SEL HOGAR ENT TLOC FAC_VIV", diseno_2014, "LLAVE_VIV LLAVE_HOG SEXO_JEFE"))),
    TSDem = list(personas, partir(paste("CONTROL VIV_SEL HOGAR N_REN ENT TLOC SEXO EDAD FAC_VIV", diseno_2014, "LLAVE_VIV LLAVE_HOG LLAVE_PER"))),
    TMMujer1 = list(mujeres, partir(paste("CONTROL VIV_SEL HOGAR N_REN ENT TLOC P5_2 P7_1 FAC_PER", diseno_2014, "LLAVE_VIV LLAVE_HOG LLAVE_MUJ C_USU"))),
    TMMujer2 = list(mujeres, partir(paste("CONTROL VIV_SEL HOGAR N_REN ENT TLOC P9_10 FAC_PER", diseno_2014, "LLAVE_VIV LLAVE_HOG LLAVE_MUJ"))),
    TFec_Hemb = list(embarazos, partir(paste("CONTROL VIV_SEL HOGAR N_REN RENGLON ENT TLOC FAC_PER", diseno_2014, "LLAVE_VIV LLAVE_HOG LLAVE_MUJ LLAVE_EMB ORDENEMB"))),
    tmigrante = list(migrantes, partir(paste("CONTROL VIV_SEL HOGAR N_MIG ENT TLOC P4_11R FAC_VIV", diseno_2014, "LLAVE_VIV LLAVE_HOG LLAVE_MIGR")))
  ),
  "2018" = recientes("FAC_PER", "FAC_VIV"),
  "2023" = recientes("FAC_MOD", "FAC_HOG")
)

# Escritura ------------------------------------------------------------------------

# Los DBF de 1992 y 1997 guardan el texto en la pagina 850 y no la declaran; los demas no
# tienen letras con acento y declaran la 1252.
escribir_dbf <- function(datos, year) {
  for (columna in names(datos)[vapply(datos, is.character, logical(1))]) {
    datos[[columna]] <- iconv(datos[[columna]], from = "UTF-8", to = if (year <= 1997) "CP850" else "CP1252")
  }
  archivo <- tempfile(fileext = ".dbf")
  foreign::write.dbf(datos, archivo)
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  bytes[30] <- as.raw(if (year <= 1997) 0x00 else 0x03)
  writeBin(bytes, archivo)
  archivo
}

# El CSV de 2023: UTF-8 sin BOM, comillas en el encabezado y en el texto, y nada en las
# celdas vacias.
escribir_csv <- function(datos) {
  names(datos) <- tolower(names(datos))
  archivo <- tempfile(fileext = ".csv")
  conexion <- file(archivo, open = "wb")
  on.exit(close(conexion))
  texto <- utils::capture.output(utils::write.csv(datos, row.names = FALSE, na = ""))
  writeBin(charToRaw(enc2utf8(paste0(paste(texto, collapse = "\r\n"), "\r\n"))), conexion)
  archivo
}
nota_2023 <- c(
  "Nota sobre las bases de datos de la ENADID 2023", "",
  "El 23 de julio de 2024 se actualiz\u00f3 la tabla TMujer1 (texto inventado para las pruebas)."
)

for (year in names(ediciones)) {
  tablas <- lapply(ediciones[[year]], function(archivo) {
    datos <- columnas(archivo[[1]], as.integer(year))
    faltan <- setdiff(archivo[[2]], names(datos))
    if (length(faltan) > 0) stop("La muestra de ", year, " no tiene ", paste(faltan, collapse = ", "))
    datos <- datos[archivo[[2]]]
    rownames(datos) <- NULL
    datos
  })
  csv <- year == "2023"
  archivos <- vapply(tablas, function(datos) if (csv) escribir_csv(datos) else escribir_dbf(datos, as.integer(year)), character(1))
  extension <- if (csv) ".csv" else if (year <= "1997") ".DBF" else ifelse(names(tablas) %in% c("tr_smi", "thogar"), ".DBF", ".dbf")
  rutas <- paste0(if (year == "1992") "BASESDBF/", if (csv) toupper(names(tablas)) else names(tablas), extension)
  binarios <- stats::setNames(archivos, rutas)
  if (csv) {
    nota <- tempfile(fileext = ".txt")
    writeBin(charToRaw(iconv(paste0(paste(nota_2023, collapse = "\r\n"), "\r\n"), "UTF-8", "CP1252")), nota)
    binarios <- c(binarios, stats::setNames(nota, "nota_bases_datos_enadid_2023.txt"))
  }
  escribir_zip(
    paste0("base_datos_enadid", substr(year, 3, 4), if (csv) "_csv" else "_dbf", ".zip"),
    tablas = list(), binarios = binarios
  )
}
message("Escritos ", length(list.files(destino)), " archivos en ", destino)
