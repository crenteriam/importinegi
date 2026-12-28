# Pruebas en vivo de denue_tablas() y denue_mapas(): descargan archivos reales del
# INEGI. Solo corren con IMPORTINEGI_EN_VIVO=true (ver
# .github/workflows/pruebas-en-vivo.yaml).
#
# Comparan la tabla (CSV) con la capa (SHP) y el corte por actividad con el corte
# por entidad, y comprueban, con las funciones del paquete, lo que se leyo de esos
# archivos el 25 de diciembre de 2026 desde un navegador, sin el paquete: el numero
# de filas, el clasificador de cada edicion y los defectos conocidos. Descargan unos
# 110 MB.
#
# Con IMPORTINEGI_DENUE_COMPLETO=true (opcion denue_completo de la tarea) leen ademas
# Colima en todas las ediciones, los dos archivos de 2012 que traen otro orden y todo
# el pais en la edicion mas reciente, y miden la memoria (2.3 GB).

# Establecimientos de Colima y de la actividad 55 de todo el pais en cada edicion.
# De 2010 a 2013 no hay archivos por actividad.
inventario_denue <- function() {
  data.frame(
    year = c(2010:2013, 2015, rep(2016:2022, each = 2), 2023, 2024, 2024, 2025, 2026, 2026),
    mes = c(7, 3, 6, 10, 1, 1, 10, 3, 11, 3, 11, 4, 11, 4, 11, 5, 11, 5, 11, 11, 5, 11, 5, 5, 11),
    colima = c(
      30967L, 31510L, 31678L, 31614L, 34954L, 35368L, 35549L, 35640L, 35752L, 35943L, 35969L, 36149L, 39216L, 39545L,
      40321L, 38566L, 38502L, 38511L, 38535L, 38633L, 38813L, 41612L, 41756L, 42073L, 42223L
    ),
    actividad_55 = c(
      NA, NA, NA, NA, 461L, 430L, 433L, 416L, 418L, 417L, 417L, 436L, 536L, 413L, 589L, 631L, 629L, 630L, 617L, 628L,
      666L, 636L, 425L, 463L, 465L
    )
  )
}

# Resultado de una llamada, sin sus mensajes, que quedan en el atributo "mensajes".
leer_denue <- function(funcion, ...) {
  mensajes <- capture_messages(resultado <- funcion(...))
  attr(resultado, "mensajes") <- mensajes
  resultado
}

# Texto de una tabla del directorio. Los nombres y los domicilios son como los dio cada
# negocio: "A&A" es correcto, y a unos cuantos les falta una letra que el INEGI perdio
# ("ALEM?N"). Se acepta uno por cada mil textos distintos: de los 50 archivos que se
# leyeron completos, el que mas trae tiene uno por cada dos mil. No se escribe ninguno: el
# registro de GitHub es publico, y el directorio trae telefonos y correos.
revisar_texto_denue <- function(datos, etiqueta) {
  textos <- grep("[A-Za-z]&[A-Za-z]", textos_distintos(datos), value = TRUE, invert = TRUE)
  revisar_texto(
    etiqueta, data.frame(TEXTO = textos, stringsAsFactors = FALSE), sin_arreglo = ceiling(length(textos) / 1000),
    mostrar = FALSE
  )
}

# Forma de cualquier tabla del directorio: tipos, claves y texto.
revisar_tabla_denue <- function(datos, etiqueta) {
  numeros <- vapply(datos, is.numeric, NA)
  expect_identical(
    names(datos)[numeros], intersect(names(datos), c("ID", "D_LLAVE", "LATITUD", "LONGITUD")), info = etiqueta
  )
  expect_true(all(grepl("^[0-9]{6}$", datos$CODIGO_ACT)), info = etiqueta)
  anchos <- denue_anchos()
  for (columna in intersect(names(anchos), names(datos))) {
    expect_true(all(is.na(datos[[columna]]) | nchar(datos[[columna]]) == anchos[[columna]]), info = paste(etiqueta, columna))
  }
  estratos <- toupper(iconv(denue_estratos(), to = "ASCII//TRANSLIT"))
  propios <- unique(datos$PER_OCU)
  propios <- toupper(iconv(propios[!is.na(propios)], to = "ASCII//TRANSLIT"))
  expect_identical(setdiff(propios, c(estratos, "NO ESPECIFICADO")), character(), info = etiqueta)
  revisar_texto_denue(datos, etiqueta)
}

# Compara la tabla y la capa de una misma llamada: los mismos establecimientos, con las
# mismas columnas y los mismos valores, y cada punto en la latitud y la longitud de su
# fila. El SHP corta los textos largos, que se comparan hasta donde llegan. `otras` son
# las columnas que escribe de otra manera y `tolerancia`, la parte de las filas que
# puede traer otra letra. `oid` dice si la capa trae ademas el numero consecutivo de sus
# filas.
comparar_denue <- function(tabla, capa, etiqueta, otras = character(), tolerancia = 0, oid = FALSE) {
  expect_s3_class(capa, "sf")
  expect_identical("OID" %in% names(capa), oid, info = etiqueta)
  expect_identical(setdiff(names(capa), "OID"), c(names(tabla), "GEOMETRY"), info = etiqueta)
  expect_identical(nrow(capa), nrow(tabla), info = etiqueta)
  puntos <- sf::st_coordinates(sf::st_transform(sf::st_geometry(capa), 4326))
  expect_lt(max(abs(puntos[, 1] - capa$LONGITUD), abs(puntos[, 2] - capa$LATITUD)), 1e-4, label = etiqueta)
  datos <- sf::st_drop_geometry(capa)
  llave <- intersect(c("ID", "D_LLAVE"), names(tabla))
  if (length(llave) == 0) {
    # En 2010 y 2011 no hay identificador: se comparan los valores de cada columna,
    # sin importar en que fila estan
    expect_equal(sort(datos$LATITUD), sort(tabla$LATITUD), tolerance = 1e-6, info = etiqueta)
    for (columna in c("CODIGO_ACT", "PER_OCU", "MUNICIPIO", "MANZANA")) {
      expect_identical(table(datos[[columna]]), table(tabla[[columna]]), info = paste(etiqueta, columna))
    }
    return(invisible(NULL))
  }
  expect_identical(anyDuplicated(tabla[[llave]]), 0L, info = etiqueta)
  datos <- datos[match(tabla[[llave]], datos[[llave]]), ]
  expect_identical(datos[[llave]], tabla[[llave]], info = etiqueta)
  expect_equal(datos$LATITUD, tabla$LATITUD, tolerance = 1e-7, info = etiqueta)
  expect_equal(datos$LONGITUD, tabla$LONGITUD, tolerance = 1e-7, info = etiqueta)
  distintas <- rep(FALSE, nrow(tabla))
  for (columna in setdiff(names(tabla)[vapply(tabla, is.character, NA)], otras)) {
    a <- tabla[[columna]]
    b <- datos[[columna]]
    a[is.na(a)] <- ""
    b[is.na(b)] <- ""
    # El campo mas angosto que corta un texto tiene siete letras
    cortado <- nchar(b) >= 7 & startsWith(a, b)
    # De 10/2016 a 11/2018, uno de los tipos de centro comercial viene vacio
    vacio <- columna == "TIPOCENCOM" & grepl("^HOSPITAL, CENTRO M", a) & b == ""
    distintas <- distintas | !(a == b | cortado | vacio)
  }
  cat("[en vivo]", etiqueta, "|", nrow(tabla), "filas |", sum(distintas), "con otro texto en la capa\n")
  expect_lte(mean(distintas), tolerancia, label = etiqueta)
}

# Registros de la capa que se lee de un zip: un valor logico por registro, TRUE si el
# archivo lo marca como borrado.
borrados_denue <- function(url) {
  zip <- suppressMessages(inegi_descargar(url))
  indice <- zip_indice_local(zip)
  nombre <- sub("shp$", "dbf", tolower(denue_ubicar_shp(indice, zip)$nombre))
  dbf <- withr::local_tempfile(fileext = ".dbf")
  zip_local_entrada(zip, indice[tolower(indice$nombre) == nombre, ], dbf)
  dbf_borrados(dbf)
}

# Lo que se compara distinto en algunas ediciones: la fecha de enero de 2016 y, en tres
# ediciones, el texto. En sus SHP, a cerca de una de cada cien filas les falta una letra
# que la tabla si trae; la funcion la repone, y unas cuantas pueden quedar distintas. En
# las demas se acepta una de cada diez mil: en Colima, a una direccion de internet le
# falta una diagonal en el SHP.
excepciones_denue <- function(year, mes) {
  list(
    otras = if (year == 2016 && mes == 1) "FECHA_ALTA" else character(),
    tolerancia = if (paste(year, mes) %in% c("2023 11", "2024 5", "2024 11")) 0.005 else 1e-4
  )
}

test_that("EN VIVO: la tabla y la capa de la actividad 55 son iguales en las 21 ediciones", {
  en_vivo()
  skip_if_not_installed("sf")
  inventario <- inventario_denue()
  for (i in which(!is.na(inventario$actividad_55))) {
    caso <- inventario[i, ]
    etiqueta <- paste0("actividad 55, ", caso$mes, "/", caso$year)
    tabla <- leer_denue(denue_tablas, caso$year, caso$mes, "nacional", actividad = "55")
    capa <- leer_denue(denue_mapas, caso$year, caso$mes, "nacional", actividad = "55")
    expect_identical(nrow(tabla), caso$actividad_55, info = etiqueta)
    expect_true(all(startsWith(tabla$CODIGO_ACT, "55")), info = etiqueta)
    revisar_tabla_denue(tabla, etiqueta)
    excepcion <- excepciones_denue(caso$year, caso$mes)
    comparar_denue(tabla, capa, etiqueta, excepcion$otras, excepcion$tolerancia)
  }
})

test_that("EN VIVO: la tabla y la capa de Colima son iguales de 2010 a 2015, con los nombres vigentes", {
  en_vivo()
  skip_if_not_installed("sf")
  inventario <- inventario_denue()
  vigentes <- names(leer_denue(denue_tablas, 2026, 11, "nacional", actividad = "55"))
  anteriores <- c(
    "AGEB", "MANZANA", "D_LLAVE", "NIC", "NOP", "TELEFONO2", "EXT_TEL1", "EXT_TEL2", "FAX", "CORREOELE2", "TIPO_UE",
    "EST_PEROCU", "ESTATUS"
  )
  for (i in which(inventario$year <= 2015)) {
    caso <- inventario[i, ]
    etiqueta <- paste("Colima", caso$year)
    tabla <- leer_denue(denue_tablas, caso$year, estado = "Colima")
    expect_identical(nrow(tabla), caso$colima, info = etiqueta)
    expect_identical(setdiff(names(tabla), c(vigentes, anteriores)), character(), info = etiqueta)
    revisar_tabla_denue(tabla, etiqueta)
    capa <- leer_denue(denue_mapas, caso$year, estado = "Colima")
    comparar_denue(tabla, capa, etiqueta, oid = caso$year <= 2011)
    # La enie que en algunas celdas viene codificada dos veces, con un acento o un
    # apostrofo como segundo caracter (texto_deshacer_doble()): en 97 de la tabla de 2010
    for (datos in list(tabla, sf::st_drop_geometry(capa))) {
      textos <- unlist(datos[vapply(datos, is.character, NA)], use.names = FALSE)
      expect_identical(sum(grepl("\u00c3[`']", textos)), 0L, info = etiqueta)
    }
  }
})

test_that("EN VIVO: cada edicion usa el clasificador que dice el paquete", {
  en_vivo()
  # Claves que solo existen en algunas versiones: los restaurantes (7221 y 7222 en el
  # SCIAN 2007; 7225 desde el de 2013) y las del sector 51
  empiezan <- function(datos, claves) any(vapply(claves, function(clave) any(startsWith(datos$CODIGO_ACT, clave)), NA))
  for (caso in list(list(2013, TRUE, FALSE), list(2015, FALSE, TRUE))) {
    datos <- leer_denue(denue_tablas, caso[[1]], estado = "Colima")
    expect_identical(empiezan(datos, c("7221", "7222")), caso[[2]], info = caso[[1]])
    expect_identical(empiezan(datos, "7225"), caso[[3]], info = caso[[1]])
  }
  catalogo <- denue_catalogo(denue_archivos())
  ediciones <- list(c(2015, 1), c(2018, 3), c(2018, 11), c(2024, 5), c(2024, 11), c(2026, 11))
  for (caso in ediciones) {
    datos <- leer_denue(denue_tablas, caso[1], caso[2], "nacional", actividad = "51")
    scian <- if (empiezan(datos, c("5131", "516", "5192"))) {
      2023
    } else if (empiezan(datos, "5173")) {
      2018
    } else if (empiezan(datos, c("5171", "5172"))) {
      2013
    }
    propias <- catalogo[catalogo$year == caso[1] & catalogo$mes == caso[2], ]
    expect_equal(scian, propias$scian, info = paste(caso, collapse = "/"))
    expect_match(attr(datos, "mensajes"), paste("con el SCIAN", scian), fixed = TRUE, all = FALSE)
  }
})

test_that("EN VIVO: los archivos por entidad y por actividad traen los mismos establecimientos", {
  en_vivo()
  for (caso in list(c(2015, 1), c(2026, 11))) {
    etiqueta <- paste("Colima, sector 51,", paste(rev(caso), collapse = "/"))
    por_actividad <- leer_denue(denue_tablas, caso[1], caso[2], "Colima", actividad = "51")
    expect_match(attr(por_actividad, "fuente"), "_51(_25022015)?_csv.zip$")
    por_entidad <- leer_denue(denue_tablas, caso[1], caso[2], "Colima")
    por_entidad <- por_entidad[startsWith(por_entidad$CODIGO_ACT, "51"), ]
    por_entidad <- por_entidad[order(por_entidad$ID), ]
    por_actividad <- por_actividad[order(por_actividad$ID), ]
    expect_gt(nrow(por_actividad), 0)
    expect_identical(names(por_actividad), names(por_entidad), info = etiqueta)
    # Si algo cambia, dice en que columnas, sin escribir los datos
    iguales <- vapply(names(por_entidad), function(columna) identical(por_actividad[[columna]], por_entidad[[columna]]), NA)
    expect_identical(names(iguales)[!iguales], character(), info = etiqueta)
  }
})

test_that("EN VIVO: la edicion mas reciente es la que se pide", {
  en_vivo()
  datos <- leer_denue(denue_tablas, 2026, "noviembre", "Colima")
  expect_identical(nrow(datos), 42223L)
  revisar_tabla_denue(datos, "Colima 11/2026")
  # En la direccion sin fecha hasta que el INEGI publique otra edicion y, despues, en
  # la que lleva la fecha
  expect_match(attr(datos, "fuente"), "/masiva/denue/(denue_06|2026_11/denue_06_1126)_csv.zip$")
  cat("[en vivo] noviembre de 2026 se descargo de", attr(datos, "fuente"), "\n")
  expect_identical(datos$CVEGEO, with(datos, paste0(CVE_ENT, CVE_MUN, CVE_LOC, CVE_AGEB, CVE_MZA)))
  expect_identical(unique(datos$CVE_ENT), "06")
  expect_identical(anyDuplicated(datos$CLEE), 0L)
})

test_that("EN VIVO: los archivos con defectos conocidos se leen como dice la ayuda", {
  en_vivo()
  skip_if_not_installed("sf")
  con_mensaje <- function(datos, texto) expect_match(attr(datos, "mensajes"), texto, fixed = TRUE, all = FALSE)

  # El encabezado esta pegado a la primera fila
  datos <- leer_denue(denue_tablas, 2016, "enero", "nacional", actividad = "51")
  expect_identical(nrow(datos), 19284L)
  revisar_tabla_denue(datos, "actividad 51, 1/2016")

  # El archivo de Zacatecas de 2011 es el de 2010
  datos <- leer_denue(denue_tablas, 2011, estado = "Zacatecas")
  expect_identical(dim(datos), c(56084L, 24L))
  con_mensaje(datos, "El archivo de Zacatecas de 2011 que publica el INEGI es el de 2010")

  # El nombre de la capa tiene acentos en una pagina de codigos de DOS
  datos <- leer_denue(denue_mapas, 2010, estado = "Quer\u00e9taro")
  expect_identical(nrow(datos), 64971L)
  con_mensaje(datos, "con datum ITRF92. Equivale a EPSG:6362.")

  # Los campos son los titulos del CSV cortados a diez letras
  datos <- leer_denue(denue_mapas, 2012, estado = "Coahuila")
  expect_identical(nrow(datos), 98345L)
  expect_identical(names(datos), names(leer_denue(denue_mapas, 2012, estado = "Colima")))
  revisar_tabla_denue(sf::st_drop_geometry(datos), "Coahuila 2012")

  # El SHP perdio todas las "A" y las "I" mayusculas con acento, que se reponen. Leido
  # completo, cinco celdas quedan con otra letra
  tabla <- leer_denue(denue_tablas, 2018, "marzo", "Morelos")
  datos <- leer_denue(denue_mapas, 2018, "marzo", "Morelos")
  expect_match(attr(datos, "fuente"), "denue_17_0318_shp.zip$")
  expect_identical(nrow(datos), 102352L)
  revisar_tabla_denue(sf::st_drop_geometry(datos), "Morelos 3/2018")
  comparar_denue(tabla, datos, "Morelos 3/2018", tolerancia = 0.0005)

  # Geometria dañada: los puntos se arman con la tabla
  datos <- leer_denue(denue_mapas, 2019, "noviembre", "Aguascalientes")
  expect_identical(nrow(datos), 60863L)
  con_mensaje(datos, "El SHP de Aguascalientes de noviembre de 2019 tiene la geometr\u00eda da\u00f1ada")
  revisar_tabla_denue(sf::st_drop_geometry(datos), "Aguascalientes 11/2019")

  # La latitud y la longitud dañadas se toman de la geometria
  datos <- leer_denue(denue_mapas, 2019, "noviembre", "nacional", actividad = "48-49")
  expect_identical(nrow(datos), 36882L)
  con_mensaje(datos, "trae da\u00f1adas las columnas `LATITUD` y `LONGITUD`")
  expect_gt(mean(datos$LATITUD > 14 & datos$LATITUD < 33.5 & datos$LONGITUD > -119 & datos$LONGITUD < -86), 0.99)

  # Dos versiones de la capa en el mismo zip. La que se lee declara 27,391 registros: los
  # que el archivo marca como borrados no son datos, igual que en leer_dbf()
  datos <- leer_denue(denue_mapas, 2017, "noviembre", "nacional", actividad = "23")
  borrados <- borrados_denue(attr(datos, "fuente"))
  tabla <- leer_denue(denue_tablas, 2017, "noviembre", "nacional", actividad = "23")
  cat("[en vivo] actividad 23, 11/2017:", length(borrados), "registros en la capa,", sum(borrados), "borrados; la tabla trae",
      nrow(tabla), "filas,", sum(!tabla$ID %in% datos$ID), "sin su punto\n")
  expect_identical(length(borrados), 27391L)
  expect_identical(nrow(datos), sum(!borrados))
})

# Colima en todas las ediciones, como tabla y como capa (235 MB); Guerrero y Jalisco en
# 2012 (115 MB), y todo el pais en la edicion mas reciente, por entidad y por actividad
# (2 GB).
test_that("EN VIVO (completo): Colima en todas las ediciones y todo el pais en la mas reciente", {
  skip_if_not(identical(Sys.getenv("IMPORTINEGI_DENUE_COMPLETO"), "true"),
              "Colima en todas las ediciones y todo el pais solo se leen con IMPORTINEGI_DENUE_COMPLETO=true")
  en_vivo()
  skip_if_not_installed("sf")
  inventario <- inventario_denue()
  for (i in which(inventario$year > 2015)) {
    caso <- inventario[i, ]
    etiqueta <- paste0("Colima, ", caso$mes, "/", caso$year)
    tabla <- leer_denue(denue_tablas, caso$year, caso$mes, "Colima")
    expect_identical(nrow(tabla), caso$colima, info = etiqueta)
    revisar_tabla_denue(tabla, etiqueta)
    excepcion <- excepciones_denue(caso$year, caso$mes)
    comparar_denue(
      tabla, leer_denue(denue_mapas, caso$year, caso$mes, "Colima"), etiqueta, excepcion$otras, excepcion$tolerancia
    )
  }
  filas <- c(Guerrero = 149113L, Jalisco = 307107L)
  for (estado in names(filas)) {
    tabla <- leer_denue(denue_tablas, 2012, estado = estado)
    expect_identical(nrow(tabla), filas[[estado]], info = estado)
    revisar_tabla_denue(tabla, paste(estado, 2012))
    # Las tablas de estas dos entidades parecen haber pasado por una hoja de calculo: se
    # muestra cuantas filas cambian, sin exigir que sean iguales
    comparar_denue(
      tabla, leer_denue(denue_mapas, 2012, estado = estado), paste(estado, 2012), otras = "FECHA_ALTA", tolerancia = 1
    )
  }

  medir <- function(etiqueta, filas, funcion, ...) {
    invisible(gc(reset = TRUE))
    inicio <- Sys.time()
    datos <- leer_denue(funcion, 2026, "noviembre", "nacional", ...)
    segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
    memoria <- gc()
    cat(sprintf(
      "[en vivo] noviembre de 2026, todo el pais, %s: %d filas, %.0f s, %.0f MB el resultado, %.0f MB como maximo\n",
      etiqueta, nrow(datos), segundos, as.numeric(utils::object.size(datos)) / 1024^2,
      sum(memoria[, max(which(colnames(memoria) == "(Mb)"))])
    ))
    expect_identical(nrow(datos), filas, info = etiqueta)
    datos
  }
  comercio <- medir("tabla del comercio al por menor", 2568060L, denue_tablas, actividad = "46")
  tabla <- medir("tabla", 6148247L, denue_tablas)
  expect_identical(anyDuplicated(tabla$ID), 0L)
  expect_setequal(comercio$ID, tabla$ID[startsWith(tabla$CODIGO_ACT, "46")])
  rm(comercio, tabla)
  capa <- medir("capa", 6148247L, denue_mapas)
  expect_identical(sf::st_crs(capa)$epsg, 4326L)
})
