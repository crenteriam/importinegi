# Genera los archivos de muestra con los que se prueba enaproce() sin conexion
# (tests/testthat/fixtures/enaproce).
#
# Uso, desde la carpeta raiz del paquete:
#
#   Rscript data-raw/muestras_enaproce.R
#
# Requiere el paquete openxlsx (solo para escribir los XLSX).
#
# Las cifras son inventadas. Las unicas del INEGI son las 30 que enaproce() corrige, que la funcion
# reconoce por su valor: salen de data-raw/enaproce_correcciones.csv. Lo que imitan los libros es la
# forma de los del INEGI, que se reviso el 30 de diciembre de 2026: nombres de los archivos, de las
# hojas y de lo que trae cada zip, titulos, encabezados y renglones, notas al pie y leyenda de la
# precision. De cada libro solo estan unos cuadros, y de cada cuadro, unas variables.
#
# 2015:
#
#   micro    1, 15 (los limites de dos variables en otra unidad), 16 (una variable con los indicadores
#            de otra estimacion y otra con datos reservados) y 38.
#   tamano   1 y 14 (encabezados con el numero de una nota).
#   sector   1.
#   grandes  1.
#   entidad  Chiapas, Chihuahua, la Ciudad de Mexico (con el nombre "Distrito Federal") e Hidalgo:
#            1 y, ademas, 2 en Chiapas (el titulo "Estimación total" repetido donde van los
#            limites) y 12 en Chihuahua (las cifras de otra tabla).
#
# 2018:
#
#   micro    1, 11a y 26 (encabezados con la letra de una nota en medio).
#   tamano   1, 13 (no aplica a las microempresas), 15, 17, 53 (dos años y notas con letra) y 54.1.
#   sector   1 y 53.
#   grandes  1 y 15, donde las claves son otras variables que en `tamano`.
#   entidad  Chihuahua, la Ciudad de Mexico e Hidalgo: 1, 17 y 53 (con cifras en 0).

if (!file.exists("DESCRIPTION")) {
  stop("Ejecuta este script desde la carpeta raiz del paquete importinegi.")
}
destino <- file.path("tests", "testthat", "fixtures", "enaproce")
unlink(destino, recursive = TRUE)
dir.create(destino, recursive = TRUE)
destino <- normalizePath(destino)
source("data-raw/muestras_comun.R")

leer_lista <- function(nombre) {
  utils::read.csv(file.path("data-raw", nombre), colClasses = "character", encoding = "UTF-8", na.strings = character())
}
cuadros <- leer_lista("enaproce_cuadros.csv")
sectores <- leer_lista("enaproce_sectores.csv")
correcciones <- leer_lista("enaproce_correcciones.csv")
bases <- leer_lista("enaproce_bases.csv")
sector <- stats::setNames(sectores$nombre, sectores$clave)

# Cifras ---------------------------------------------------------------------------------------

# Una variable: sus estimaciones con el coeficiente de variacion, el error estandar y los limites de
# confianza de 95 %. Donde la estimacion es una marca ("*" o "NA") o es 0, lo demas es "NA".
variable <- function(estimacion, coeficiente, escala = 1) {
  valor <- suppressWarnings(as.numeric(estimacion))
  coeficiente <- rep(coeficiente, length.out = length(valor))
  mitad <- 1.96 * coeficiente * valor / 100
  exacto <- function(x) formatC(x, format = "f", digits = 9, drop0trailing = TRUE)
  celdas <- cbind(
    exacto(valor), exacto(coeficiente), exacto(valor * coeficiente / 100), exacto(pmax(valor - mitad, 0) * escala),
    exacto((valor + mitad) * escala)
  )
  sin_precision <- is.na(valor) | valor == 0
  celdas[sin_precision, -1] <- "NA"
  celdas[is.na(valor), 1] <- estimacion[is.na(valor)]
  celdas
}

# Hojas ----------------------------------------------------------------------------------------

mayuscula <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
titulo_y_unidad <- function(year, grupo, tabla) {
  cuadro <- cuadros[cuadros$year == year & cuadros$grupo == grupo & cuadros$tabla == tabla, ]
  final <- " [(]([^()]*pesos( por persona)?|porcentaje)[)]$"
  con_unidad <- grepl(final, cuadro$titulo)
  list(
    titulo = sub(final, "", cuadro$titulo), anios = sub("-", " y ", cuadro$anios, fixed = TRUE),
    unidad = if (con_unidad) mayuscula(sub(paste0("^.*", final), "\\1", cuadro$titulo)) else NA
  )
}

# En una celda combinada, el texto solo esta en la primera columna: se quita donde repite al de la
# variable anterior, si tambien son iguales los de arriba.
combinar <- function(niveles) {
  for (i in rev(seq_len(nrow(niveles)))) {
    arriba <- apply(niveles[seq_len(i), , drop = FALSE], 2, paste, collapse = "\r")
    niveles[i, duplicated(arriba)] <- NA
  }
  niveles
}

# Un cuadro. `etiquetas` son sus renglones; `encabezados`, una lista con los niveles del encabezado de
# cada variable, y `variables`, una lista con las salidas de variable().
hoja_de <- function(year, grupo, tabla, corte, etiquetas, encabezados, variables, area = NA, por = "",
                    notas = character(), repetido = FALSE) {
  dice <- titulo_y_unidad(year, grupo, tabla)
  es_2015 <- year == 2015
  ancho <- if (es_2015) 4 else 5
  columnas <- 2 + ancho * length(variables)
  rellenar <- function(x) c(x, rep(NA, columnas - length(x)))
  # Los niveles van en los renglones 5 y 6 (2015) o del 6 al 8 (2018)
  alto <- if (es_2015) 2 else 3
  niveles <- combinar(vapply(encabezados, function(x) c(x, rep(NA, alto - length(x))), character(alto)))
  renglones <- matrix(NA_character_, alto, columnas)
  renglones[, 2 + ancho * (seq_along(variables) - 1) + 1] <- niveles
  renglones[1, 1] <- corte
  bloques <- do.call(cbind, lapply(variables, function(x) if (es_2015) x[, c(1, 2, 4, 5), drop = FALSE] else x))
  intervalo <- if (repetido) "Estimaci\u00f3n total" else "Intervalo de confianza al 95%"
  celdas <- if (es_2015) {
    rbind(
      rellenar("Indicadores de precisi\u00f3n estad\u00edstica"), rellenar(paste0(dice$titulo, ". ", dice$anios)),
      rellenar(area), rellenar(dice$unidad), renglones,
      c(NA, NA, rep(c("Estimaci\u00f3n total", "C.V.", intervalo, NA), length(variables))),
      c(NA, NA, rep(c(NA, NA, "L\u00edmite inferior", "L\u00edmite superior"), length(variables)))
    )
  } else {
    rbind(
      rellenar("INEGI. Encuesta Nacional sobre Productividad y Competitividad (ENAPROCE 2018)"), NA,
      rellenar(paste0("Indicadores de precisi\u00f3n ", dice$titulo, por, ", ", dice$anios)), rellenar(area),
      rellenar(if (area == "Estados Unidos Mexicanos") dice$unidad else NA), renglones,
      c(NA, NA, rep(c("Estimaci\u00f3n Total", "C.V.\n(%)", "Error Est\u00e1ndar", intervalo, NA), length(variables))),
      c(NA, NA, rep(c(NA, NA, NA, "Limite inferior", "Limite superior"), length(variables)))
    )
  }
  marcas <- c(bloques)
  fuente <- "Fuente: INEGI. Muestra con datos inventados."
  pie <- if (es_2015) {
    list(
      NA, c(NA, "Coeficiente de Variaci\u00f3n", "Rango", "Caracter\u00edstica"), c(NA, NA, "0% - 20%", "Buena"),
      c(NA, NA, NA, "Utilizar \u00fanicamente  para  fines descriptivos"), NA,
      if ("NA" %in% marcas) "NA: No aplicable.", if ("*" %in% marcas) "*: Cifra confidencial.", notas, fuente
    )
  } else {
    list(
      if ("*" %in% marcas) "* Cifra confidencial.", if ("NA" %in% marcas) "NA: No aplica.",
      if ("PyMES" %in% etiquetas) "PyMES: Peque\u00f1as y medianas empresas.", notas, fuente,
      c("Nota:", "Las estimaciones est\u00e1n coloreadas de acuerdo con su nivel de precisi\u00f3n."),
      c(NA, "CV en el rango de:", NA), c(NA, "30% en adelante", "Baja")
    )
  }
  # Cada nota ocupa un renglon; los renglones con varias celdas son de la leyenda
  pie <- unlist(lapply(pie, function(x) if (identical(x, notas)) as.list(x) else if (!is.null(x)) list(x)), recursive = FALSE)
  celdas <- rbind(celdas, cbind(etiquetas, NA, bloques), do.call(rbind, lapply(pie, rellenar)))
  dimnames(celdas) <- NULL
  celdas
}

# La hoja "Índice" de un libro, con los cuadros que trae
indice_de <- function(year, grupo, tablas) {
  suyos <- cuadros[cuadros$year == year & cuadros$grupo == grupo & cuadros$tabla %in% tablas, ]
  rbind(c("T\u00edtulo", "Hoja"), cbind(suyos$titulo, suyos$tabla))
}

# Escribe el libro de una base. En "entidad", `hojas` es una lista con las hojas de cada entidad, y
# `nombre`, el de su archivo en el zip.
escribir_base <- function(year, base, hojas, nombre = NULL) {
  suya <- bases[bases$year == year & bases$base == base, ]
  completo <- function(hojas) c(list("\u00cdndice" = indice_de(year, suya$grupo, names(hojas))), hojas)
  if (base != "entidad") {
    return(libro_de(suya$archivo, completo(hojas)))
  }
  escribir_zip_crudo(suya$archivo, lapply(names(hojas), function(clave) {
    libro <- sprintf(nombre, clave)
    libro_de(libro, completo(hojas[[clave]]), tempdir())
    ruta <- file.path(tempdir(), libro)
    list(nombre = charToRaw(libro), contenido = readBin(ruta, "raw", file.size(ruta)))
  }))
}

# Edicion de 2015 --------------------------------------------------------------------------------

regiones <- c("Total", "Norte", "Centro-Occidente", "Centro", "Sur-Sureste")
micro_15 <- function(tabla, encabezados, variables, ...) {
  hoja_de(2015, "micro", tabla, "Regi\u00f3n geogr\u00e1fica", regiones, encabezados, variables, ...)
}
interrumpe <- variable(c(9000, 2000, 1500, 3000, 2500), c(12, 14, 21, 27, 35))
# Los indicadores de cuatro cifras son los de otra estimacion
otra <- variable(c(9900, 2000, 1800, 3500, 2900), c(12, 14, 21, 27, 35))
interrumpe[, 4:5] <- otra[, 4:5]
exigencias <- variable(c("900", "*", "400", "*", "300"), c(22, 0, 31, 0, 29))
escribir_base(2015, "micro", list(
  "1" = micro_15("1", list("Total de microempresas"), list(variable(c(1000, 200, 300, 260, 240) * 1000, c(2, 4, 4, 3, 5)))),
  "15" = micro_15("15", list(
    c("2013", "Total de personal capacitado"), c("2013", "Costo de la capacitaci\u00f3n"),
    c("2014", "Total de personal capacitado"), c("2014", "Costo de la capacitaci\u00f3n")
  ), list(
    variable(c(8000, 1000, 2000, 2400, 2600), c(5, 9, 12, 11, 10)),
    variable(c(90.5, 20.25, 15.75, 30, 24.5), c(9, 14, 18, 20, 22), 1e6),
    variable(c(8800, 1100, 2200, 2600, 2900), c(5, 9, 12, 11, 10)),
    variable(c(99.5, 22.25, 17.75, 33, 26.5), c(9, 14, 18, 20, 32), 1e-6)
  )),
  "16" = micro_15("16", list(
    c("2013", "Interrumpe la producci\u00f3n"), c("2013", "Mayores exigencias salariales\n del personal")
  ), list(interrumpe, exigencias)),
  "38" = micro_15("38", list("Red de Apoyo al Emprendedor", "Programas de prueba"), list(
    variable(c(5000, 1000, 900, 2000, 1100), c(6, 10, 12, 10, 15)), variable(c(400, 100, 0, 200, 100), c(18, 25, 0, 30, 41))
  ))
))

tamanos_15 <- c("Total", "Mediana", "Peque\u00f1a", "Micro")
total_15 <- variable(c(1100, 10, 90, 1000) * 1000, c(2, 0.5, 0.7, 2.2))
escribir_base(2015, "tamano", list(
  "1" = hoja_de(2015, "mipymes", "1", "Tama\u00f1o de empresa", tamanos_15, list("Total de empresas"), list(total_15)),
  "14" = hoja_de(2015, "mipymes", "14", "Tama\u00f1o de empresa", tamanos_15, list(
    "Remuneraci\u00f3n promedio mensual de personal dependiente1", "Remuneraci\u00f3n promedio mensual de personal directivo2"
  ), list(
    variable(c("6000.5", "9000.25", "7000.75", "NA"), c(1, 2, 3, 0)), variable(c("16000.5", "19000.25", "15000.75", "NA"), 4)
  ), notas = c("1 C\u00e1lculo con el total del personal dependiente", "2 C\u00e1lculo con el personal directivo"))
))
escribir_base(2015, "sector", list("1" = hoja_de(
  2015, "mipymes", "1", "Gran sector", c("Total", "Manufacturas", "Comercio", "Servicios"), list("Total de empresas"),
  list(variable(c(1100, 150, 600, 350) * 1000, c(2, 6, 3, 4)))
)))
escribir_base(2015, "grandes", list("1" = hoja_de(
  2015, "mipymes", "1", "Tama\u00f1o de empresa", "Grande", list("Total de empresas"), list(variable(3000, 0.5))
)))

entidad_15 <- function(area, tabla, claves, encabezados, variables, ...) {
  hoja_de(2015, "mipymes", tabla, "Sectores estrat\u00e9gicos", sector[claves], encabezados, variables, area = area, ...)
}
empresas <- function(area, claves, desde) {
  entidad_15(area, "1", claves, list("Total de empresas"), list(variable(desde + seq_along(claves) * 10, 2 + seq_along(claves))))
}
# En la tabla 12 de Chihuahua, lo que publica el INEGI: las cifras con sus indicadores
de_12 <- correcciones[correcciones$entidad == "08" & correcciones$tabla == "12", ]
con_12 <- unique(de_12$sector)
personal <- lapply(split(de_12, factor(de_12$variable, unique(de_12$variable))), function(una) {
  celdas <- variable(una$publicado, 8)
  celdas[, 1] <- una$publicado
  celdas
})
escribir_base(2015, "entidad", list(
  "07" = list(
    "1" = empresas("Chiapas", c("01", "06", "RE"), 100),
    "2" = entidad_15("Chiapas", "2", c("01", "06", "RE"), list("Total de ventas"), list(
      variable(c(700.5, 150.25, 1100.75), c(14, 16, 31))
    ), repetido = TRUE)
  ),
  "08" = list(
    "1" = empresas("Chihuahua", con_12, 300),
    "12" = entidad_15("Chihuahua", "12", con_12, list(
      c("Total de personal por tipo de funci\u00f3n", "Directivos y de supervisi\u00f3n"),
      c("Total de personal por tipo de funci\u00f3n", "Operativo y de apoyo"), c("Mujeres", "Directivos y de supervisi\u00f3n")
    ), unname(personal))
  ),
  "09" = list("1" = empresas("Distrito Federal", c("08", "09", "RE"), 900)),
  "13" = list("1" = empresas("Hidalgo", c("01", "06", "07", "RE"), 200))
), "pyme sectores estrategicos %s.xlsx")

# Edicion de 2018 --------------------------------------------------------------------------------

pais <- "Estados Unidos Mexicanos"
micro_18 <- function(tabla, encabezados, variables, ...) {
  hoja_de(2018, "micro", tabla, "Tama\u00f1o de Empresa", "Micro", encabezados, variables, area = pais, ...)
}
escribir_base(2018, "micro", list(
  "1" = micro_18("1", list("Total de microempresas"), list(variable(1100000, 3.5))),
  "11a" = micro_18("11a", list("Total", "Hombre", "Mujer"), list(
    variable(1100000, 3.5), variable(600000, 4.5), variable(500000, 5.5)
  )),
  "26" = micro_18("26", list(
    "Total", "Visit\u00f3 a un competidor para ver qu\u00e9 productos a est\u00e1n disponibles",
    "Hizo alguna promoci\u00f3n en las redes sociales b y en internet", "Ninguna de las anteriores\u2026"
  ), list(variable(800000, 4), variable(300000, 6.5), variable(150000, 9), variable("*", 0)),
  notas = c("a Bienes o servicios.", "bFacebook, twitter."))
))

tamanos_18 <- c("Total", "PyMES", "Micro")
por_tamano <- function(tabla, encabezados, variables, ...) {
  hoja_de(
    2018, "mipymes", tabla, "Tama\u00f1o de Empresa", tamanos_18, encabezados, variables, area = pais,
    por = " por tama\u00f1o de empresa", ...
  )
}
acceso <- function(valores) {
  list(
    variable(valores * c(200000, 20000, 180000), c(11, 2.5, 12)), variable(valores * c(25000.5, 21000.25, 4000.25), c(18, 22, 19)),
    variable(valores * c(300000.5, 250000.25, 50000.25), c(9, 10, 31))
  )
}
en_acceso <- unlist(lapply(c("2016", "2017"), function(anio) {
  lapply(c("Total de empresas", "Recursos propiosa y utilidades reinvertidas", "Banca comercial b"), function(x) c(anio, x))
}), recursive = FALSE)
de_acceso <- c("a Due\u00f1os, herencia, familia y amigos.", "b Ejemplo de banco, etc\u00e9tera.")
escribir_base(2018, "tamano", list(
  "1" = por_tamano("1", list("Total de empresas"), list(variable(c(1200000, 100000, 1100000), c(3.5, 0.5, 3.7)))),
  "13" = por_tamano("13", list(
    c("2016", "Total", "Directivos y de supervisi\u00f3n"), c("2016", "Mujeres", "Directivos y de supervisi\u00f3n"),
    c("2017", "Total", "Directivos y de supervisi\u00f3n")
  ), list(
    variable(c("5000", "5000", "NA"), 1.5), variable(c("2000", "2000", "NA"), 2.5), variable(c("5200", "5200", "NA"), 1.5)
  )),
  "15" = por_tamano("15", list(c("Remuneraci\u00f3n anual del personal", "2016"), c("Remuneraci\u00f3n anual del personal", "2017")), list(
    variable(c(4500.5, 2200.25, 2300.25), 1.5), variable(c(4700.5, 2300.25, 2400.25), 1.5)
  )),
  "17" = por_tamano("17", list("2016", "2017"), list(
    variable(c(160000, 15000, 145000), c(7, 1.5, 7.5)), variable(c(170000, 16000, 154000), c(7, 1.5, 7.5))
  )),
  "53" = por_tamano("53", en_acceso, c(acceso(1), acceso(1.1)), notas = de_acceso),
  "54.1" = por_tamano("54.1", list("Empresas", "Meses"), list(
    variable(c(80000, 6000, 74000), c(12, 2.5, 13)), variable(c(22.5, 30.25, 21.75), c(5.5, 2, 6))
  ))
))
grandes_sectores <- c("Total", "Manufacturas", "Comercio", "Servicios")
por_sector <- function(tabla, encabezados, variables, ...) {
  hoja_de(
    2018, "mipymes", tabla, "Gran Sector", grandes_sectores, encabezados, variables, area = pais, por = " por gran sector", ...
  )
}
escribir_base(2018, "sector", list(
  "1" = por_sector("1", list("Total de empresas"), list(variable(c(1200000, 160000, 640000, 400000), c(3.5, 6, 5, 7)))),
  "53" = por_sector("53", en_acceso[1:2], list(
    variable(c(200000, 30000, 110000, 60000), c(11, 19.5, 15, 24)), variable(c(25000.5, 5000, 12000.5, 8000), c(18, 30, 26, 44))
  ), notas = de_acceso[1])
))
escribir_base(2018, "grandes", list(
  "1" = hoja_de(
    2018, "mipymes", "1", "Tama\u00f1o de Empresa", "Grande", list("Total de empresas"), list(variable(3200, 0.5)), area = pais,
    notas = "Nota: Muestra de una nota de las empresas grandes."
  ),
  "15" = hoja_de(
    2018, "mipymes", "15", "Tama\u00f1o de Empresa", "Grande", list(
      c("Remuneraci\u00f3n anual del personal", "2016", "Total"),
      c("Remuneraci\u00f3n anual del personal", "2016", "Directivo y de supervisi\u00f3n")
    ), list(variable(6000.5, 14), variable(2000.25, 19)), area = pais
  )
))

entidad_18 <- function(area, claves, desde) {
  hoja <- function(tabla, encabezados, variables) {
    hoja_de(
      2018, "mipymes", tabla, "Sectores Estrat\u00e9gicos", sector[claves], encabezados, variables, area = area,
      por = " por sectores estrat\u00e9gicos", notas = if (tabla == "53") de_acceso[1] else character()
    )
  }
  n <- seq_along(claves)
  list(
    "1" = hoja("1", list("Total de empresas"), list(variable(desde + n * 10, 2 + n))),
    "17" = hoja("17", list("2016", "2017"), list(variable(desde / 10 + n, 20 + n * 3), variable(desde / 10 + 2 * n, 20 + n * 2))),
    "53" = hoja("53", en_acceso[1:2], list(variable(desde / 5 + n, 25 + n), variable(c(0, "*", desde / 2 + n[-(1:2)]), 40)))
  )
}
escribir_base(2018, "entidad", list(
  "08" = entidad_18("Chihuahua", c("01", "02", "07", "11", "13", "RE"), 300),
  "09" = entidad_18("Ciudad de M\u00e9xico", c("08", "09", "RE"), 900),
  "13" = entidad_18("Hidalgo", c("01", "06", "07", "RE"), 200)
), "se_ENAPROCE18_ipe_%s.xlsx")

archivos <- list.files(destino, full.names = TRUE)
message(length(archivos), " archivos, ", round(sum(file.size(archivos)) / 1024), " KB")
