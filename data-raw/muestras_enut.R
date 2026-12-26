# Genera los archivos de muestra con los que se prueba enut() sin conexion
# (tests/testthat/fixtures/enut).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_enut.R
#
# Los datos son inventados. Imitan la forma de los cinco zip de la Encuesta
# Nacional sobre Uso del Tiempo, que se leyeron completos el 22 de noviembre y
# el 24 de diciembre de 2026: los nombres de los archivos, de las carpetas y de
# las columnas son los del INEGI (cada tabla lleva solo unas cuantas columnas).
# Cada muestra se llama como el archivo que imita:
#
#   enut_2002_dbf.zip     Un zip por tabla dentro del zip. En los hogares, dos
#                         campos con Ñ (TAMAÑO_LOC y TAMAÑO). Los tiempos son
#                         numeros.
#   enut_2009_dbf.zip     El modulo, en dos archivos; tabla de cuidados.
#   bd_enut14_dbf.zip     Un zip por base, con los mismos nombres de archivo. El
#                         modulo, en tres archivos: en la base general, con las
#                         personas en distinto orden. Los factores de la base
#                         general son texto ("0470"). NUM_PER esta en blanco. La
#                         base general trae una nota del INEGI.
#   enut_2019_bd_csv.zip  Una carpeta por base, con los mismos nombres de
#                         archivo. CVE_ENT solo esta en las viviendas y en el
#                         modulo de la base general. Los factores van con
#                         comillas o sin ellas segun la tabla, y tres de los
#                         cuatro CSV de la base indigena empiezan con la marca
#                         de orden de bytes. Nota del INEGI en la base general.
#                         FAC_PER de los residentes que no estan en el modulo es
#                         cero o, solo en la base general, una celda en blanco.
#   enut_2024_bd_csv.zip  Nombres de archivo en minusculas, variables creadas
#                         (en otro orden que el modulo) y un XLSX que no es una
#                         tabla. Una persona no especifico el tiempo que dedico
#                         a dormir (99).
#
# Otras tres son las mismas, con algo que falta, para probar lo que dice la
# funcion si el INEGI cambia sus archivos. Se guardan aqui, y no se arman en la
# prueba, porque utils::zip() necesita el programa externo zip (H-36):
#
#   enut_2002_sin_trabajo.zip  Sin el zip interno del modulo.
#   enut_2019_incompleto.zip   Sin la carpeta de la base indigena y con otro
#                              nombre en la columna CVE_ENT de las viviendas.
#   enut_2024_sin_modulo.zip   Sin el archivo del modulo.
#
# En todas hay tres viviendas (dos de la Ciudad de Mexico y una de Jalisco),
# cuatro hogares, ocho residentes y seis personas de 12 años o mas. En 2002 no
# hay tabla de viviendas y el modulo tiene una fila por residente. Las bases de
# poblacion indigena tienen dos viviendas, dos hogares, tres residentes y dos
# personas de 12 años o mas.

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path(normalizePath("tests/testthat/fixtures"), "enut")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
source("data-raw/muestras_comun.R")

# Utilidades ------------------------------------------------------------------

# Crea un zip en una carpeta temporal, para guardarlo dentro de otro. Los
# argumentos son los de escribir_zip().
zip_interno <- function(nombre, ...) {
  anterior <- destino
  destino <<- tempfile("interno_")
  on.exit(destino <<- anterior)
  dir.create(destino)
  # foreign::write.dbf() advierte que NUM_PER no tiene ningun dato: es lo que se busca
  suppressWarnings(escribir_zip(nombre, ...))
  file.path(destino, nombre)
}

# Escribe un DBF y pone en su encabezado los nombres de campo que no son ASCII,
# en la pagina de codigos de Windows, como en el archivo del INEGI.
# foreign::write.dbf() no sabe escribirlos. `campos` da el nombre definitivo de
# cada campo; los demas no cambian.
escribir_dbf <- function(datos, campos) {
  archivo <- tempfile(fileext = ".dbf")
  foreign::write.dbf(datos, archivo)
  bytes <- readBin(archivo, "raw", n = file.size(archivo))
  # Byte 29 del encabezado: pagina de codigos 1252
  bytes[30] <- as.raw(0x03)
  for (campo in names(campos)) {
    lugar <- 32 * match(campo, names(datos)) + 1:11
    nombre <- iconv(campos[[campo]], from = "UTF-8", to = "CP1252", toRaw = TRUE)[[1]]
    bytes[lugar] <- c(nombre, raw(11 - length(nombre)))
  }
  writeBin(bytes, archivo)
  archivo
}

# Escribe un CSV como los del INEGI: UTF-8, fin de linea CRLF y todas las celdas
# entre comillas, salvo las de las columnas de `sueltas`. Con `marca`, empieza
# con la marca de orden de bytes.
escribir_csv <- function(datos, sueltas = character(), marca = FALSE) {
  celdas <- lapply(names(datos), function(columna) {
    valores <- ifelse(is.na(datos[[columna]]), "", as.character(datos[[columna]]))
    if (columna %in% sueltas) valores else paste0("\"", valores, "\"")
  })
  lineas <- c(paste0("\"", names(datos), "\"", collapse = ","), do.call(paste, c(celdas, sep = ",")))
  archivo <- tempfile(fileext = ".csv")
  conexion <- file(archivo, open = "wb")
  on.exit(close(conexion))
  if (marca) {
    writeBin(as.raw(c(0xef, 0xbb, 0xbf)), conexion)
  }
  writeBin(charToRaw(enc2utf8(paste0(paste(lineas, collapse = "\r\n"), "\r\n"))), conexion)
  archivo
}

# Quita un archivo de los que van en un zip.
sin <- function(archivos, nombre) {
  stopifnot(nombre %in% names(archivos))
  archivos[names(archivos) != nombre]
}

# Viviendas, hogares y residentes ---------------------------------------------

# Cada residente: vivienda, hogar, renglon, parentesco, sexo y edad.
residentes <- tabla(
  vivienda = c(1, 1, 1, 2, 2, 2, 3, 3),
  hogar = c(1, 1, 1, 1, 1, 2, 1, 1),
  renglon = c("01", "02", "03", "01", "02", "01", "01", "02"),
  paren = c("1", "2", "3", "1", "3", "1", "1", "3"),
  sexo = c("1", "2", "2", "2", "1", "2", "1", "1"),
  edad = c(40, 38, 8, 25, 13, 70, 33, 5)
)
# En las bases de poblacion indigena, los tres primeros son de dos viviendas
indigenas <- residentes[c(1, 3, 7), ]
indigenas$vivienda <- c(1, 1, 2)
entidad <- c("09", "09", "14")

de_12 <- function(personas) personas[personas$edad >= 12, , drop = FALSE]
hogares_de <- function(personas) unique(personas[c("vivienda", "hogar")])
viviendas_de <- function(personas) unique(personas["vivienda"])

# Factores: el de la vivienda 1 es 100, el de la 2, 200 y el de la 3, 300; el
# del hogar suma 10 por hogar, y el de la persona, ademas, su renglon.
factor_viv <- function(d) 100L * as.integer(d$vivienda)
factor_hog <- function(d) factor_viv(d) + 10L * as.integer(d$hogar)
factor_per <- function(d) factor_hog(d) + as.integer(d$renglon)

# 2002 ------------------------------------------------------------------------

folio <- function(d) paste0(entidad[d$vivienda], c("1001", "1002", "1005")[d$vivienda], d$hogar - 1)
h <- hogares_de(residentes)
hogares <- tabla(
  FOLIO = folio(h), TAMANO_LOC = c("1", "1", "1", "2"), CLASE_HOG = "2", TAMANO = c(3L, 2L, 1L, 2L),
  INGTOT = c(9903.55, 16178.87, 267283.58, 1200), FACTOR = factor_viv(h)
)
sdem <- tabla(
  FOLIO = folio(residentes), NR = residentes$renglon, PARENTESCO = residentes$paren, SEXO = residentes$sexo,
  EDAD = as.integer(residentes$edad), FACTOR = factor_viv(residentes)
)
# Una fila por residente; los menores de 12 años, sin tiempos
menor <- residentes$edad < 12
modulo <- tabla(
  FOLIO = folio(residentes), NR = residentes$renglon,
  T5A = ifelse(menor, NA, c(40.5, 0, 0, 48.25, 5, 0, 36, 0)), A1 = ifelse(menor, NA, 56.3333),
  FACTOR = factor_viv(residentes)
)
noresidentes <- tabla(
  FOLIO = folio(residentes[c(1, 1, 7), ]), PERSONA = c(1L, 2L, 1L), SEXO = c("2", "2", "1"),
  B = c(12.5, 3.25, NA), FACTOR = c(100L, 100L, 300L)
)
enies <- c(TAMANO_LOC = "TAMA\u00d1O_LOC", TAMANO = "TAMA\u00d1O")
documento <- list("documento.pdf" = "%PDF-1.4 (muestra)")
cuestionario <- list("cuest_enut02.pdf" = "%PDF-1.4 (muestra)")
archivos_2002 <- c(
  "descripcion_02.zip" = zip_interno("descripcion_02.zip", list(), otros = documento),
  "clasificacion_02.zip" = zip_interno("clasificacion_02.zip", list(), otros = documento),
  "hogares_02.zip" = zip_interno("hogares_02.zip", list(), binarios = c("hogares.dbf" = escribir_dbf(hogares, enies))),
  "poblacion_02.zip" = zip_interno("poblacion_02.zip", list("poblacion.dbf" = sdem)),
  "residentes_02.zip" = zip_interno("residentes_02.zip", list("no_residentes.dbf" = noresidentes)),
  "trabajo_02.zip" = zip_interno("trabajo_02.zip", list("trabajo.dbf" = modulo))
)
escribir_zip("enut_2002_dbf.zip", tablas = list(), otros = cuestionario, binarios = archivos_2002)
escribir_zip("enut_2002_sin_trabajo.zip", tablas = list(), otros = cuestionario, binarios = sin(archivos_2002, "trabajo_02.zip"))

# 2009 y 2014 -----------------------------------------------------------------

# Llaves: la clave de la entidad y un consecutivo, vivienda, hogar y renglon.
llave_control <- function(d, year, nivel) {
  control <- if (year == 2009) c("0001", "0001", "0003") else c("00010", "00010", "00030")
  llave <- tabla(
    CONTROL = paste0(entidad[d$vivienda], control[d$vivienda]), VIV_SEL = c("01", "02", "01")[d$vivienda]
  )
  if (nivel >= 2) {
    llave$HOGAR <- sprintf(if (year == 2009) "%d" else "%02d", as.integer(d$hogar))
  }
  if (nivel >= 3) {
    llave$N_REN <- d$renglon
  }
  llave
}
unir <- function(...) cbind(..., stringsAsFactors = FALSE)
# Horas y minutos de lunes a viernes y de sabado y domingo, como texto
tiempo <- function(n, prefijo, primera = 1) {
  datos <- lapply(0:3, function(k) sprintf("%02d", (seq_len(n) * (7 + k) + 5 * k) %% (if (k %% 2 == 0) 40 else 60)))
  stats::setNames(as.data.frame(datos, stringsAsFactors = FALSE), paste0(prefijo, "_", primera + 0:3))
}

v <- viviendas_de(residentes)
p <- de_12(residentes)
diseno09 <- function(d) tabla(LOC = "1", EST_DIS = "00012", UPM_DIS = sprintf("%05d", d$vivienda), REGION = "3", MUN = "005")
modulo1 <- unir(llave_control(p, 2009, 3), tabla(P4_1 = "2"), tiempo(nrow(p), "P5_1_1", 2), diseno09(p), tabla(FAC_PER = factor_per(p)))
modulo2 <- unir(llave_control(p, 2009, 3), tabla(P5_8_1 = "1"), tiempo(nrow(p), "P5_8", 2), diseno09(p), tabla(FAC_PER = factor_per(p)))
# La primera persona cuida a dos y la cuarta, a una
cuida <- p[c(1, 1, 3), ]
escribir_zip("enut_2009_dbf.zip", tablas = list(
  "TCuidados.dbf" = unir(llave_control(cuida, 2009, 3), tabla(N_REF = c("02", "03", "02")), tiempo(3, "P5_10_1", 2),
                         diseno09(cuida), tabla(FAC_PER = factor_per(cuida))),
  "THogar.dbf" = unir(llave_control(h, 2009, 2), tabla(NUM_PER = c("03", "02", "01", "02")), diseno09(h), tabla(FAC_VIV = factor_viv(h))),
  "TModulo1.dbf" = modulo1,
  "TModulo2.dbf" = modulo2,
  "TNoResidentes.dbf" = unir(llave_control(h[1:2, ], 2009, 2), tabla(N_REN_NR = "01", PAREN_NR = c("6", "5")), diseno09(h[1:2, ]),
                             tabla(FAC_PER = c(111L, 211L))),
  "TSDem.dbf" = unir(llave_control(residentes, 2009, 3), tabla(PAREN = residentes$paren, SEXO = residentes$sexo, EDAD = sprintf("%02d", residentes$edad)),
                     diseno09(residentes), tabla(FAC_PER = factor_per(residentes), FAC_VIV = factor_viv(residentes))),
  "TVivienda.DBF" = unir(llave_control(v, 2009, 1), tabla(P1_1 = c("1", "2", NA)), diseno09(v), tabla(FAC_VIV = factor_viv(v)))
), otros = list("FD_ENUT09.pdf" = "%PDF-1.4 (muestra)"))

# Tablas de una base de 2014. En la general, los factores son texto con ceros a
# la izquierda, el estrato se llama EDIS y hay tamaño de localidad (TLOC).
tablas_2014 <- function(personas, general) {
  factor_de <- function(valores, ancho) if (general) sprintf(paste0("%0", ancho, "d"), valores) else valores
  diseno <- function(d) {
    datos <- tabla(UPM_DIS = sprintf("%05d", d$vivienda))
    if (general) tabla(TLOC = "4", datos, EDIS = "012") else tabla(datos, EST_DIS = "1")
  }
  v <- viviendas_de(personas)
  h <- hogares_de(personas)
  p <- de_12(personas)
  parte <- function(prefijo, orden) {
    unir(llave_control(p, 2014, 3), tiempo(nrow(p), prefijo), diseno(p), tabla(FAC_PER = factor_de(factor_per(p), 5)))[orden, , drop = FALSE]
  }
  en_orden <- seq_len(nrow(p))
  list(
    thogar = unir(llave_control(h, 2014, 2), tabla(NUM_PER = rep(NA_character_, nrow(h)), N_INF = "01"), diseno(h),
                  tabla(FAC_VIV = factor_de(factor_viv(h), 4))),
    tmodulo1 = parte("P6_1_1", en_orden),
    tmodulo2 = parte("P6_7_1", if (general) c(4, 1, 6, 2, 5, 3) else en_orden),
    tmodulo3 = parte("P6_14_1", rev(en_orden)),
    tnoresidentes = unir(llave_control(h[1, ], 2014, 2), tabla(N_REN_NR = "01", PAREN_NR = "6", P8_7_1_1 = "1")),
    tsdem = unir(llave_control(personas, 2014, 3), tabla(PAREN = personas$paren, SEXO = personas$sexo, EDAD = sprintf("%02d", personas$edad)),
                 diseno(personas), tabla(FAC_VIV = factor_de(factor_viv(personas), 4),
                                         FAC_PER = factor_de(ifelse(personas$edad < 12, 0L, factor_per(personas)), 5))),
    tvivienda = unir(llave_control(v, 2014, 1), tabla(P1_1 = "1", MENOR10 = "1"), diseno(v), tabla(FAC_VIV = factor_de(factor_viv(v), 4)))
  )
}
nota <- function(factores) {
  paste0(
    "NOTA: (muestra) Se reemplazaron los archivos de base de datos debido a que se actualizaron las estimaciones de ",
    "poblaci\u00f3n; las variables que se ajustaron fueron ", factores, "."
  )
}
general14 <- tablas_2014(residentes, general = TRUE)
names(general14) <- c("THOGAR.dbf", "TMODULO1.dbf", "TMODULO2.dbf", "TMODULO3.dbf", "TNORESIDENTES.dbf", "TSDem.dbf", "TVivienda.dbf")
indigena14 <- tablas_2014(indigenas, general = FALSE)
names(indigena14) <- c("THogar.DBF", "TModulo1.DBF", "TModulo2.DBF", "TModulo3.DBF", "TNoResidentes.DBF", "TSDem.DBF", "TVivienda.DBF")
escribir_zip("bd_enut14_dbf.zip", tablas = list(), binarios = c(
  "Enut2014_PoblacionIndigena.zip" = zip_interno("Enut2014_PoblacionIndigena.zip", indigena14),
  "Enut2014.zip" = zip_interno("Enut2014.zip", general14, otros = list("nota_bd_enut_2014.txt" = nota("FAC_VIV y FAC_PER")))
))

# 2019 ------------------------------------------------------------------------

# En la base indigena, la UPM lleva otra numeracion.
llave_upm <- function(d, general, nivel) {
  upm <- if (general) c("0001201", "0001201", "0002102") else c("0001601", "0000007")
  llave <- tabla(UPM = upm[d$vivienda], VIV_SEL = (if (general) c("01", "02", "01") else c("01", "03"))[d$vivienda])
  if (nivel >= 2) {
    llave$HOGAR <- as.character(d$hogar)
  }
  if (nivel >= 3) {
    llave$N_REN <- d$renglon
  }
  llave
}
tablas_2019 <- function(personas, general) {
  diseno <- function(d, nivel) {
    datos <- tabla(EST_DIS = "012", UPM_DIS = llave_upm(d, general, nivel)$UPM)
    if (general) unir(tabla(TLOC = "1"), datos) else datos
  }
  geografia <- function(d) if (general) tabla(CVEGEO = entidad[d$vivienda], CVE_ENT = entidad[d$vivienda]) else NULL
  juntar <- function(...) do.call(unir, Filter(Negate(is.null), list(...)))
  v <- viviendas_de(personas)
  h <- hogares_de(personas)
  p <- de_12(personas)
  de_la_persona <- ifelse(personas$edad < 12, 0L, factor_per(personas))
  if (general) {
    de_la_persona[personas$edad == 8] <- NA
  }
  list(
    TVIVIENDA = juntar(llave_upm(v, general, 1), tabla(P1_1 = "1"), geografia(v), tabla(MENOR10 = "1"), diseno(v, 1), tabla(FAC_VIV = factor_viv(v))),
    THOGAR = juntar(llave_upm(h, general, 2), tabla(N_INF = "01", P2_4A_1 = NA), diseno(h, 2), tabla(FAC_HOG = factor_hog(h))),
    TSDEM = juntar(llave_upm(personas, general, 3), tabla(PAREN = personas$paren, SEXO = personas$sexo, EDAD = sprintf("%02d", personas$edad)),
                   diseno(personas, 3), tabla(FAC_HOG = factor_hog(personas), FAC_PER = de_la_persona)),
    TMODULO = juntar(llave_upm(p, general, 3), tabla(P4_1 = if (general) "2" else "1", P4_1C = if (general) NA else "0934"), tiempo(nrow(p), "P6_1_1"), geografia(p),
                     tabla(SEXO = p$sexo, EDAD_V = sprintf("%02d", p$edad)), diseno(p, 3), tabla(FAC_PER = factor_per(p)))
  )
}
general19 <- tablas_2019(residentes, general = TRUE)
indigena19 <- tablas_2019(indigenas, general = FALSE)
nota_2019 <- list("enut_2019/nota_bd_enut_2019.txt" = nota("FAC_VIV, FAC_HOG y FAC_PER"))
# Los factores van con comillas o sin ellas, como en los archivos del INEGI
archivos_2019 <- c(
  "enut_2019/THOGAR.csv" = escribir_csv(general19$THOGAR, "FAC_HOG"),
  "enut_2019/TMODULO.csv" = escribir_csv(general19$TMODULO, "FAC_PER"),
  "enut_2019/TSDEM.csv" = escribir_csv(general19$TSDEM, "FAC_PER"),
  "enut_2019/TVIVIENDA.csv" = escribir_csv(general19$TVIVIENDA),
  "enut_2019_indigena/THOGAR.csv" = escribir_csv(indigena19$THOGAR, "FAC_HOG", marca = TRUE),
  "enut_2019_indigena/TMODULO.csv" = escribir_csv(indigena19$TMODULO, "FAC_PER"),
  "enut_2019_indigena/TSDEM.csv" = escribir_csv(indigena19$TSDEM, c("FAC_HOG", "FAC_PER"), marca = TRUE),
  "enut_2019_indigena/TVIVIENDA.csv" = escribir_csv(indigena19$TVIVIENDA, "FAC_VIV", marca = TRUE)
)
escribir_zip("enut_2019_bd_csv.zip", tablas = list(), otros = nota_2019, binarios = archivos_2019)
incompletos <- archivos_2019[startsWith(names(archivos_2019), "enut_2019/")]
otro_nombre <- general19$TVIVIENDA
names(otro_nombre)[names(otro_nombre) == "CVE_ENT"] <- "ENTIDAD"
incompletos[["enut_2019/TVIVIENDA.csv"]] <- escribir_csv(otro_nombre)
escribir_zip("enut_2019_incompleto.zip", tablas = list(), otros = nota_2019, binarios = incompletos)

# 2024 ------------------------------------------------------------------------

# Las llaves son la concatenacion de CONTROL, VIV_SEL, HOGAR y N_REN, que van al
# final de cada tabla.
identificacion_24 <- function(d, nivel) {
  partes <- tabla(CONTROL = paste0(entidad[d$vivienda], c("00012", "00012", "00031")[d$vivienda]), VIV_SEL = c("01", "02", "01")[d$vivienda])
  if (nivel >= 2) {
    partes$HOGAR <- as.character(d$hogar)
  }
  if (nivel >= 3) {
    partes$N_REN <- d$renglon
  }
  partes
}
llaves_24 <- function(d, nivel, persona = NULL) {
  partes <- identificacion_24(d, nivel)
  vivienda <- paste0(partes$CONTROL, partes$VIV_SEL)
  llaves <- tabla(LLAVEVIV = vivienda)
  if (nivel == 2) {
    llaves <- tabla(LLAVEHOG = paste0(vivienda, partes$HOGAR), llaves)
  }
  if (nivel == 3) {
    llaves$LLAVEHOG <- paste0(vivienda, partes$HOGAR)
    llaves <- unir(stats::setNames(tabla(paste0(llaves$LLAVEHOG, partes$N_REN)), persona), llaves)
  }
  llaves
}
comunes_24 <- function(d) {
  tabla(CVEGEO = entidad[d$vivienda], CVE_ENT = entidad[d$vivienda], TLOC = "1", MENOR10 = "1", EST_DIS = "0012",
        UPM_DIS = sprintf("%05d", d$vivienda))
}
dormir <- tabla(
  P6_1_1_1 = c("40", "35", "99", "42", "38", "36"), P6_1_1_2 = c("00", "30", "99", "00", "15", "00"),
  P6_1_1_3 = c("16", "15", "99", "18", "14", "17"), P6_1_1_4 = c("00", "00", "99", "30", "00", "45")
)
# Tiempos de las variables creadas: texto de 21 caracteres
horas_24 <- function(x) sprintf("%021.17f", x)
trabajo <- c(62.5, 48.25, 0, 71 + 1 / 3, 12, 55.75)
catalogo_2024 <- list("enut_2024_cat.xlsx" = "(muestra: no es una tabla)")
archivos_2024 <- c(
  "tvivienda.csv" = escribir_csv(unir(llaves_24(v, 1), tabla(P1_1 = "1"), comunes_24(v), tabla(FAC_VIV = factor_viv(v)), identificacion_24(v, 1)), "FAC_VIV"),
  "thogar.csv" = escribir_csv(unir(llaves_24(h, 2), tabla(P2_4_1 = NA), comunes_24(h), tabla(FAC_HOG = factor_hog(h)), identificacion_24(h, 2)), "FAC_HOG"),
  "tsdem.csv" = escribir_csv(
    unir(llaves_24(residentes, 3, "LLAVESDE"), tabla(PAREN = residentes$paren, SEXO = residentes$sexo, EDAD = sprintf("%02d", residentes$edad)),
         comunes_24(residentes), tabla(FAC_HOG = factor_hog(residentes)), identificacion_24(residentes, 3)), "FAC_HOG"
  ),
  "tmodulo.csv" = escribir_csv(
    unir(llaves_24(p, 3, "LLAVEMOD"), tabla(SEXO = p$sexo, EDAD_V = sprintf("%02d", p$edad), P4_1C = "0934"), dormir, comunes_24(p),
         tabla(FAC_PER = factor_per(p)), identificacion_24(p, 3)), "FAC_PER"
  ),
  "tvar_crea.csv" = escribir_csv(
    unir(llaves_24(p, 3, "LLAVEMOD"), tabla(ACTIV_PROD_CON_CP = horas_24(trabajo + 1), ACTIV_PROD_SIN_CP = horas_24(trabajo), EDAD = sprintf("%02d", p$edad), SEXO = p$sexo),
         comunes_24(p), tabla(COND_IND = c("1", "2", "2", "2", "2", "9"), FAC_PER = factor_per(p)), identificacion_24(p, 3))[c(2, 1, 3:6), ], "FAC_PER"
  )
)
escribir_zip("enut_2024_bd_csv.zip", tablas = list(), otros = catalogo_2024, binarios = archivos_2024)
escribir_zip("enut_2024_sin_modulo.zip", tablas = list(), otros = catalogo_2024, binarios = sin(archivos_2024, "tmodulo.csv"))

message("Muestras de la ENUT escritas en ", destino, ": ", paste(list.files(destino), collapse = ", "))
