# Genera los archivos de muestra con los que se prueba endutih() sin conexion
# (tests/testthat/fixtures/endutih).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_endutih.R
#
# Los datos son inventados. Imitan la forma de los 11 zip de la ENDUTIH de 2015 a
# 2025, que se leyeron completos el 26 de diciembre de 2026: los nombres de los
# archivos, de las carpetas y de las columnas, y el orden de estas, son los del
# INEGI (cada tabla lleva solo unas cuantas). Cada muestra se llama como el zip
# que imita. Lo que cambia entre ediciones:
#
#   Archivos    tic_2015_hogares, tr_endutih_hogares (2018) o ti25hog. El de las
#               viviendas de 2015 se llama tic_2015_vivendas. De 2017 a 2021 van
#               en una carpeta. La extension es .dbf o .DBF, a veces en un mismo
#               zip.
#   Usuarios    Desde 2020, en dos archivos con las mismas personas; en 2024, en
#               distinto orden.
#   Llaves      UPM y VIV_SEL (UPM_DIS y VIV_SEL en 2016), HOGAR y el renglon, que
#               cambia de nombre. HOGAR es "1" en 2017, 2018, 2020 y 2024, y "01"
#               en las demas.
#   Entidad     ENT hasta 2023 y CVE_ENT desde 2024. No esta en 2019 ni en los
#               residentes de 2015 y 2016.
#   Factores    FACTOR, FAC_VIV, FAC_HOG o FAC_HOGAR.
#   Edad        Texto hasta 2019 y numero desde 2020.
#   DBF         dBASE IV hasta 2018, sin pagina de codigos; dBASE III en 2019 y en
#               tres archivos de 2025, y Visual FoxPro en los demas, con su columna
#               interna _NullFlags y 263 bytes reservados en el encabezado.
#
# En todas hay tres viviendas (dos de la Ciudad de Mexico, con la misma UPM, y una
# de Jalisco), cuatro hogares, ocho residentes y cuatro usuarios. En 2016 hay
# ademas un residente cuyo hogar no esta en las otras tablas, como los 170 del
# archivo del INEGI.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "endutih")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Datos -----------------------------------------------------------------------

personas <- tabla(
  vivienda = c(1, 1, 1, 2, 2, 2, 3, 3),
  hogar = c(1, 1, 1, 1, 1, 2, 1, 1),
  renglon = c(1, 2, 3, 1, 2, 1, 1, 2),
  paren = c("1", "2", "3", "1", "3", "1", "1", "3"),
  sexo = c("1", "2", "2", "2", "1", "2", "1", "1"),
  edad = c(40, 38, 8, 25, 13, 70, 33, 5)
)
hogares <- unique(personas[c("vivienda", "hogar")])
# En cada hogar responde una persona de 6 años o mas: la segunda del primero y la
# primera de los demas
elegidas <- personas[c(2, 4, 6, 7), ]

# Columnas que puede tener una tabla, con el nombre que lleva en cada edicion. `d`
# son las viviendas, los hogares o las personas de la tabla.
columnas <- function(d, year) {
  cual <- d$vivienda
  dos <- function(valor) sprintf("%02d", as.integer(valor))
  comunes <- tabla(
    UPM = c("0100007", "0100007", "0200003")[cual], VIV_SEL = c("01", "02", "01")[cual],
    UPM_DIS = c("00031", "00031", "00520")[cual], EST_DIS = c("001", "001", "014")[cual],
    DOMINIO = c("U", "U", "R")[cual], TLOC = c("1", "1", "4")[cual], ESTRATO = c("3", "2", "1")[cual],
    CD = c("01", "01", "02")[cual], CD_ENDUTIH = c("01", "01", "02")[cual],
    ENT = c("09", "09", "14")[cual], CVE_ENT = c("09", "09", "14")[cual], CVEGEO = c("09", "09", "14")[cual],
    MUN = c("002", "003", "039")[cual], LOC = "0001", ESTATUS = "Cifras definitivas",
    P1_1 = c("3", "3", "2")[cual], P2_1 = c("3", "3", "2")[cual],
    FACTOR = 100L * as.integer(cual), FAC_VIV = 100L * as.integer(cual)
  )
  if (is.null(d$hogar)) {
    return(comunes)
  }
  comunes$HOGAR <- if (year %in% c(2017, 2018, 2020, 2024)) as.character(d$hogar) else dos(d$hogar)
  comunes$FAC_HOG <- comunes$FAC_HOGAR <- comunes$FAC_VIV + 10L * as.integer(d$hogar)
  if (year <= 2016) {
    comunes$FACTOR <- comunes$FAC_HOG
  }
  if (is.null(d$renglon)) {
    # El hogar 2 de la vivienda 2 no tiene internet. Hasta 2016, esa pregunta es
    # P4_5, y P4_4 es por que no tienen computadora
    internet <- ifelse(cual == 2 & d$hogar == 2, "2", "1")
    comunes$P4_4 <- if (year <= 2016) ifelse(internet == "2", "1", NA) else internet
    comunes$P4_5 <- if (year <= 2016) internet else ifelse(internet == "2", NA, "1")
    comunes$P4_3A <- ifelse(internet == "2", "Prefiere salir a la ca\u00f1ada", NA)
    return(comunes)
  }
  for (renglon in c("NREN", "NRENELEGI", "N_REN", "NUM_REN", "NUMREN")) {
    comunes[[renglon]] <- dos(d$renglon)
  }
  comunes$PARENTES <- comunes$PAREN <- d$paren
  comunes$SEXO <- d$sexo
  comunes$EDAD <- if (year <= 2019) dos(d$edad) else as.integer(d$edad)
  comunes$FAC_PER <- comunes$FAC_HOG + as.integer(d$renglon)
  # La persona de 70 años no usa computadora, internet ni celular
  usa <- d$edad < 70
  comunes$P6_1 <- comunes$P7_1 <- comunes$P8_1 <- comunes$P8_3 <- ifelse(usa, "1", "2")
  abierta <- ifelse(usa, NA, "Se le hace dif\u00edcil, a\u00fan no aprende")
  for (pregunta in c("P6_2E", "P8_13_8E", "P8_14A", "P8_2A")) {
    comunes[[pregunta]] <- abierta
  }
  comunes
}

# Columnas de cada tabla, en el orden del INEGI ---------------------------------

partir <- function(texto) strsplit(texto, " ", fixed = TRUE)[[1]]
diseno <- "UPM_DIS EST_DIS DOMINIO TLOC ESTRATO"
entidad <- function(year) if (year == 2019) "" else if (year <= 2023) " ENT" else " CVE_ENT CVEGEO ESTATUS"

columnas_viviendas <- function(year) {
  switch(
    as.character(year),
    "2015" = "UPM VIV_SEL ENT MUN LOC P1_1 P2_1 TLOC UPM_DIS EST_DIS FACTOR",
    "2016" = "UPM_DIS VIV_SEL ENT P1_1 P2_1 CD TLOC EST_DIS FACTOR",
    "2017" = "UPM VIV_SEL P1_1 P2_1 CD_ENDUTIH FACTOR UPM_DIS EST_DIS DOMINIO ENT",
    "2018" = paste("UPM VIV_SEL P1_1 P2_1 ENT CD_ENDUTIH FAC_VIV", diseno),
    paste0("UPM VIV_SEL P1_1 P2_1 FAC_VIV ", diseno, entidad(year))
  )
}
columnas_hogares <- function(year) {
  switch(
    as.character(year),
    "2015" = "UPM VIV_SEL HOGAR P4_4 P4_5 UPM_DIS EST_DIS ENT FACTOR",
    "2016" = "UPM_DIS VIV_SEL HOGAR P4_4 P4_5 ENT CD EST_DIS FACTOR",
    "2017" = "UPM VIV_SEL HOGAR P4_4 P4_5 CD_ENDUTIH ENT FAC_HOG UPM_DIS EST_DIS",
    "2018" = paste("UPM VIV_SEL HOGAR P4_4 P4_5 ENT CD_ENDUTIH FAC_HOG", diseno),
    paste0("UPM VIV_SEL HOGAR ", if (year == 2025) "P4_3A ", "P4_4 P4_5 FAC_HOG ", diseno, entidad(year))
  )
}
columnas_residentes <- function(year) {
  switch(
    as.character(year),
    "2015" = "UPM VIV_SEL HOGAR NREN PARENTES SEXO EDAD UPM_DIS EST_DIS FACTOR",
    "2016" = "UPM_DIS VIV_SEL HOGAR NREN PARENTES SEXO EDAD EST_DIS FACTOR",
    "2017" = "UPM VIV_SEL HOGAR N_REN PAREN SEXO EDAD CD_ENDUTIH ENT FAC_HOG UPM_DIS EST_DIS",
    "2018" = paste("UPM VIV_SEL HOGAR NUM_REN PAREN SEXO EDAD ENT CD_ENDUTIH FAC_HOG", diseno),
    "2019" = paste("UPM VIV_SEL HOGAR NUMREN PAREN SEXO EDAD FAC_HOG", diseno),
    paste0("UPM VIV_SEL HOGAR NUM_REN PAREN SEXO EDAD FAC_HOGAR ", diseno, entidad(year))
  )
}
columnas_usuarios <- function(year) {
  switch(
    as.character(year),
    "2015" = "UPM VIV_SEL HOGAR NRENELEGI P6_1 P6_2E P7_1 P8_1 UPM_DIS EST_DIS ENT FAC_PER",
    "2016" = "UPM_DIS VIV_SEL HOGAR NREN P6_1 P7_1 P8_1 ENT CD EST_DIS SEXO EDAD FAC_PER",
    "2017" = "UPM VIV_SEL HOGAR N_REN P6_1 P7_1 P8_1 P8_13_8E CD_ENDUTIH ENT FAC_PER EDAD SEXO",
    "2018" = paste("UPM VIV_SEL HOGAR NUM_REN EDAD P6_1 P7_1 P8_1 P8_14A ENT CD_ENDUTIH FAC_PER", diseno, "SEXO"),
    "2019" = paste("UPM VIV_SEL HOGAR NUMREN EDAD P6_1 P7_1 P8_1 P8_14A FAC_PER", diseno, "PAREN SEXO"),
    paste0("UPM VIV_SEL HOGAR NUM_REN EDAD P6_1 P7_1 FAC_PER ", diseno, " PAREN SEXO", entidad(year))
  )
}
columnas_usuarios2 <- function(year) {
  paste0("UPM VIV_SEL HOGAR NUM_REN EDAD P8_1 P8_2A P8_3 FAC_PER ", diseno, " PAREN SEXO", entidad(year))
}

# Archivos ----------------------------------------------------------------------

# Escribe un DBF como los del INEGI. foreign::write.dbf() solo escribe dBASE III
# sin pagina de codigos: lo demas se pone en los bytes del encabezado. `version`
# es el primer byte y `pagina`, el 30. Los de Visual FoxPro llevan una columna
# interna de tipo "0", con un bit por columna que marca las celdas nulas, y 263
# bytes reservados despues de la lista de campos.
escribir_dbf <- function(datos, version, pagina) {
  for (columna in names(datos)[vapply(datos, is.character, logical(1))]) {
    datos[[columna]] <- iconv(datos[[columna]], from = "UTF-8", to = "CP1252")
  }
  nulas <- vapply(datos, is.na, logical(nrow(datos)))
  campos <- ncol(datos)
  ancho <- if (version == 0x30) ceiling(campos / 8) else 0
  if (ancho > 0) {
    datos[["_NullFlags"]] <- strrep("#", ancho)
  }
  archivo <- tempfile(fileext = ".dbf")
  foreign::write.dbf(datos, archivo)
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  bytes[c(1, 30)] <- as.raw(c(version, pagina))
  if (ancho > 0) {
    entero <- function(posiciones) sum(as.numeric(bytes[posiciones]) * c(1, 256))
    encabezado <- entero(9:10)
    registro <- entero(11:12)
    bytes[32 * (campos + 1) + c(12, 19)] <- as.raw(c(0x30, 0x05))
    for (fila in seq_len(nrow(datos))) {
      marcas <- packBits(c(nulas[fila, ], rep(FALSE, 8 * ancho - campos)))
      bytes[encabezado + fila * registro - ancho + seq_len(ancho)] <- marcas
    }
    bytes <- append(bytes, raw(263), after = encabezado)
    bytes[9:10] <- as.raw(c((encabezado + 263) %% 256, (encabezado + 263) %/% 256))
  }
  writeBin(bytes, archivo)
  archivo
}

for (year in 2015:2025) {
  residentes <- personas
  if (year == 2016) {
    residentes <- rbind(residentes, tabla(vivienda = 3, hogar = 2, renglon = 1, paren = "1", sexo = "2", edad = 51))
  }
  tablas <- list(
    viviendas = columnas(tabla(vivienda = 1:3), year)[partir(columnas_viviendas(year))],
    hogares = columnas(hogares, year)[partir(columnas_hogares(year))],
    residentes = columnas(residentes, year)[partir(columnas_residentes(year))],
    usuarios = columnas(elegidas, year)[partir(columnas_usuarios(year))]
  )
  if (year >= 2020) {
    orden <- if (year == 2024) c(3, 1, 4, 2) else 1:4
    tablas$usuarios2 <- columnas(elegidas[orden, ], year)[partir(columnas_usuarios2(year))]
  }
  nombres <- switch(
    as.character(year),
    "2015" = paste0("tic_2015_", c("vivendas", "hogares", "residentes", "usuarios")),
    "2018" = paste0("tr_endutih_", names(tablas)),
    "2025" = c("ti25viv", "ti25hog", "ti25res", "ti25usu", "ti25usu2"),
    paste0("tic_", year, "_", names(tablas))
  )
  mayusculas <- year %in% c(2021, 2023, 2024) | (year == 2020 & names(tablas) %in% c("viviendas", "hogares"))
  rutas <- paste0(if (year %in% 2017:2021) "Base de datos/", nombres, ifelse(mayusculas, ".DBF", ".dbf"))
  foxpro <- year %in% 2020:2024 | (year == 2025 & names(tablas) %in% c("viviendas", "residentes"))
  archivos <- vapply(seq_along(tablas), function(i) {
    version <- if (foxpro[i]) 0x30 else if (year <= 2018) 0x43 else 0x03
    escribir_dbf(tablas[[i]], version, pagina = if (foxpro[i] || year == 2019) 0x03 else 0x00)
  }, character(1))
  zip <- paste0(if (year >= 2022) "endutih" else "dutih", year, "_bd_dbf.zip")
  escribir_zip(zip, tablas = list(), binarios = stats::setNames(archivos, rutas))
}
message("Escritos ", length(list.files(destino)), " archivos en ", destino)
