test_that("rellenar_clave() completa las claves con ceros a la izquierda", {
  expect_identical(rellenar_clave(c(6L, 18L, NA), 2L), c("06", "18", NA))
  expect_identical(rellenar_clave(c(1, 10, 100), 3L), c("001", "010", "100"))
  expect_identical(rellenar_clave(c("6", "06", " 18 ", NA, ""), 2L), c("06", "06", "18", NA, ""))
  expect_identical(rellenar_clave(c("12", "003A", "1A"), 4L), c("0012", "003A", "001A"))
})

test_that("poblacion_normalizar_claves() reconoce las claves por nombre", {
  datos <- data.frame(ent = c(6, 18), CVE_MUN = c("1", "20"), LOC = c("1", "9998"),
                      POBTOT = c(5L, 6L), stringsAsFactors = FALSE)
  normal <- poblacion_normalizar_claves(datos)
  expect_identical(normal$ent, c("06", "18"))
  expect_identical(normal$CVE_MUN, c("001", "020"))
  expect_identical(normal$LOC, c("0001", "9998"))
  expect_identical(normal$POBTOT, c(5L, 6L))
  expect_identical(columna_clave(datos, "ent"), "ent")
  expect_identical(columna_clave(datos, "mun"), "CVE_MUN")
  expect_identical(columna_clave(datos, "ageb"), NA_character_)
})

test_that("poblacion_clasificar_nivel() identifica los totales del ITER", {
  iter <- data.frame(
    ENTIDAD = c("00", "00", "06", "06", "06", "06", "06", "06"),
    MUN     = c("000", "000", "000", "000", "001", "001", "001", "001"),
    LOC     = c("0000", "9998", "0000", "9999", "0000", "0001", "9998", "0350"),
    stringsAsFactors = FALSE
  )
  expect_identical(
    poblacion_clasificar_nivel(iter, "iter"),
    c("nacional", "agregado", "entidad", "agregado", "municipio", "localidad", "agregado", "localidad")
  )
  expect_null(poblacion_clasificar_nivel(iter[, c("ENTIDAD", "MUN")], "iter"))
})

test_that("poblacion_clasificar_nivel() identifica los totales por AGEB y manzana", {
  ageb <- data.frame(
    ENTIDAD = "06",
    MUN  = c("000", "002", "002", "002", "002"),
    LOC  = c("0000", "0000", "0001", "0001", "0001"),
    AGEB = c("0000", "0000", "0000", "003A", "003A"),
    MZA  = c("000", "000", "000", "000", "010"),
    stringsAsFactors = FALSE
  )
  expect_identical(poblacion_clasificar_nivel(ageb, "ageb"),
                   c("entidad", "municipio", "localidad", "ageb", "manzana"))
  expect_null(poblacion_clasificar_nivel(ageb[, c("ENTIDAD", "MUN", "LOC")], "ageb"))
})

test_that("poblacion_filtrar_nivel() avisa si la tabla no tiene claves geograficas", {
  datos <- data.frame(A = 1:2, B = c("x", "y"), stringsAsFactors = FALSE)
  expect_identical(poblacion_filtrar_nivel(datos, 2010L, "iter", "todos", TRUE), datos)
  expect_error(poblacion_filtrar_nivel(datos, 2010L, "iter", "municipio", TRUE),
               "No se puede filtrar por `nivel`.*Usa nivel = \"todos\"")
  expect_warning(resultado <- poblacion_filtrar_nivel(datos, 2010L, "iter", "localidad", FALSE),
                 "se devuelven todas las filas")
  expect_identical(resultado, datos)
})

test_that("poblacion_filtrar_nivel() avisa que filas quita solo si no se indico `nivel`", {
  iter <- data.frame(ENTIDAD = "06", MUN = c("000", "001", "001", "001"), LOC = c("0000", "0000", "0001", "9998"),
                     stringsAsFactors = FALSE)
  expect_message(
    localidades <- poblacion_filtrar_nivel(iter, 2010L, "iter", "localidad", FALSE),
    paste0(
      "No indicaste `nivel`: se devuelven solo las localidades. Se quitaron 3 filas que el INEGI publica en la base ",
      "\"iter\" de 2010: los totales por entidad, por municipio y de las localidades de una y de dos viviendas. ",
      "Para conservarlas usa nivel = \"todos\"."
    ),
    fixed = TRUE
  )
  expect_identical(localidades$LOC, "0001")
  # Lo que se pide con `nivel` no lleva aviso
  expect_no_message(pedidas <- poblacion_filtrar_nivel(iter, 2010L, "iter", "localidad", TRUE))
  expect_identical(pedidas, localidades)
  # Ni una tabla que solo tiene localidades: no se quita nada
  expect_no_message(iguales <- poblacion_filtrar_nivel(localidades, 2010L, "iter", "localidad", FALSE))
  expect_identical(iguales, localidades)
})

test_that("poblacion_avisar_nivel() nombra los totales que se quitaron, y ninguno mas", {
  aviso <- function(...) sub("\n$", "", testthat::capture_messages(poblacion_avisar_nivel(...)))
  fin <- "Para conservarlas usa nivel = \"todos\"."
  de_la_base <- function(cuantas, base, year) paste("Se quitaron", cuantas, "filas que el INEGI publica en la base", base, "de", year)
  expect_identical(
    aviso(1995L, "iter", rep(c("nacional", "entidad", "municipio", "agregado"), c(1, 32, 2428, 4000))),
    paste0(
      "No indicaste `nivel`: se devuelven solo las localidades. ", de_la_base("6,461", "\"iter\"", 1995), ": los totales del ",
      "pa\u00eds, por entidad, por municipio y de las localidades de una y de dos viviendas. ", fin
    )
  )
  expect_identical(
    aviso(2020L, "ageb", c("entidad", "municipio", "localidad", "ageb", "ageb")),
    paste0(
      "No indicaste `nivel`: se devuelven solo las manzanas. ", de_la_base(5, "\"ageb\"", 2020),
      ": los totales por entidad, por municipio, por localidad y por AGEB. ", fin
    )
  )
  expect_identical(
    aviso(2025L, "resultados", c("agregado", "nacional", "municipio", "entidad")),
    paste0(
      "No indicaste `nivel`: se devuelven solo las localidades. ", de_la_base(4, "\"resultados\"", 2025), ": los totales del ",
      "pa\u00eds, por entidad, por municipio y de las localidades de menos de 50,000 habitantes. ", fin
    )
  )
  expect_identical(aviso(2005L, "viviendas", "entidad"), paste(
    "No indicaste `nivel`: se devuelven solo las localidades. Se quit\u00f3 1 fila que el INEGI publica en la base",
    "\"viviendas\" de 2005: los totales por entidad. Para conservarla usa nivel = \"todos\"."
  ))
  # En una sesion que escribe los decimales con coma, R no agrega su advertencia.
  withr::local_options(OutDec = ",")
  expect_no_warning(mil <- aviso(1995L, "iter", rep("entidad", 1234)))
  expect_match(mil, "Se quitaron 1,234 filas", fixed = TRUE)
})

test_that("unir_y() y enumerar_y() unen varios textos", {
  expect_identical(unir_y("a"), "a")
  expect_identical(unir_y(c("a", "b")), "a y b")
  expect_identical(unir_y(c("a", "b", "c")), "a, b y c")
  expect_identical(unir_y(character()), "")
  expect_identical(enumerar_y(c("a", "b", "c")), "\"a\", \"b\" y \"c\"")
  expect_identical(enumerar_y(2014:2015), "2014 y 2015")
  # Antes del sonido i, "e"
  expect_identical(enumerar_y(c("a", "delfftip", "infcomti")), "\"a\", \"delfftip\" e \"infcomti\"")
  expect_identical(unir_y(c("TIPDELIT", "INFRACCI")), "TIPDELIT e INFRACCI")
  expect_identical(unir_y(c("agua", "hielo")), "agua y hielo")
})

test_that("combinar_tablas() une entidades con columnas o tipos distintos", {
  a <- data.frame(ENT = "06", X = 1:2, stringsAsFactors = FALSE)
  b <- data.frame(ENT = "18", X = 3L, stringsAsFactors = FALSE)
  expect_identical(combinar_tablas(list(a)), a)
  expect_identical(combinar_tablas(list(a, b)),
                   data.frame(ENT = c("06", "06", "18"), X = 1:3, stringsAsFactors = FALSE))

  # Una columna numerica en una entidad y de texto en otra queda como texto
  texto <- data.frame(ENT = "18", X = "003", stringsAsFactors = FALSE)
  expect_identical(combinar_tablas(list(a, texto))$X, c("1", "2", "003"))

  extra <- data.frame(ENT = "18", Y = "z", stringsAsFactors = FALSE)
  expect_warning(unida <- combinar_tablas(list(a, extra)), "no tienen las mismas columnas")
  expect_named(unida, c("ENT", "X", "Y"))
  expect_identical(unida$X, c(1L, 2L, NA))
  expect_identical(unida$Y, c(NA, NA, "z"))
})

# Conversion de tipos tal como la hacia el motor antes de convertir cada
# entidad por separado: unir primero y convertir despues. Sirve de referencia
# para comprobar que el resultado no cambio.
convertir_original <- function(datos, texto = NULL, ceros = FALSE) {
  protegidas <- tolower(texto %||% character())
  for (columna in names(datos)) {
    valores <- datos[[columna]]
    if (!is.character(valores) || tolower(columna) %in% protegidas) {
      next
    }
    presentes <- trimws(valores[!is.na(valores)])
    if (length(presentes) == 0) {
      next
    }
    es_numero <- grepl("^-?[0-9]+(\\.[0-9]+)?$", presentes)
    es_clave <- grepl("^-?0[0-9]", presentes)
    if (all(es_numero) && (ceros || !any(es_clave))) {
      numeros <- as.numeric(valores)
      enteros <- !any(grepl(".", presentes, fixed = TRUE)) &&
        all(abs(numeros) <= .Machine$integer.max, na.rm = TRUE)
      datos[[columna]] <- if (enteros) as.integer(numeros) else numeros
    }
  }
  datos
}

preparar_original <- function(tablas, base) {
  datos <- combinar_tablas(tablas)
  datos <- poblacion_normalizar_claves(datos)
  faltantes <- poblacion_faltantes(base)
  if (!is.null(faltantes)) {
    datos <- limpiar_faltantes(datos, faltantes)
  }
  datos <- convertir_original(datos, texto = columnas_texto(datos), ceros = base == "muestra")
  altitud <- grep("^ALTITUD$", names(datos), ignore.case = TRUE, value = TRUE)
  if (length(altitud) > 0) {
    datos[altitud] <- convertir_original(datos[altitud], ceros = TRUE)
  }
  datos
}

test_that("poblacion_preparar() convierte cada entidad y da el mismo resultado que unir primero", {
  a <- data.frame(
    ENT = "06", MUN = c("1", "2"), EDAD = c("034", "008"), OCUPA = c("0123", "0201"),
    PESO = c("1.5", "2"), GRANDE = c("2147483648", "1"), SALDO = c("-5", "3"), VACIA = NA_character_,
    ALTITUD = c("0020", "1500"), NUMVIV = c("00001", "00002"), CODIGO = c("05", "12"), POBMAS = c("*", "7"),
    stringsAsFactors = FALSE
  )
  b <- data.frame(
    ENT = "18", MUN = "3", EDAD = "45", OCUPA = "A10", PESO = "3", GRANDE = "7", SALDO = "1",
    VACIA = NA_character_, ALTITUD = "30", NUMVIV = "00009", CODIGO = "7", POBMAS = "N/D",
    stringsAsFactors = FALSE
  )
  # Como la entrega un DBF: claves y edad numericas, y sin la columna CODIGO
  c <- data.frame(
    ENT = 1L, MUN = 4L, EDAD = 70L, OCUPA = "0300", PESO = "4", GRANDE = "8", SALDO = "0",
    VACIA = NA_character_, ALTITUD = "0040", NUMVIV = "00010", POBMAS = "2", stringsAsFactors = FALSE
  )
  for (base in c("muestra", "iter", "entorno")) {
    for (tablas in list(list(a), list(b), list(a, b), list(b, a))) {
      expect_identical(poblacion_preparar(function() tablas, base), preparar_original(tablas, base), info = base)
    }
    expect_warning(nuevo <- poblacion_preparar(function() list(a, b, c), base), "no tienen las mismas columnas")
    expect_warning(original <- preparar_original(list(a, b, c), base), "no tienen las mismas columnas")
    expect_identical(nuevo, original, info = base)
  }

  dos <- poblacion_preparar(function() list(a, b), "muestra")
  expect_identical(dos$ENT, c("06", "06", "18"))
  expect_identical(dos$MUN, c("001", "002", "003"))
  expect_identical(dos$EDAD, c(34L, 8L, 45L))
  # Una columna con un valor que no es numero en una entidad queda como texto
  # en todas, con sus ceros
  expect_identical(dos$OCUPA, c("0123", "0201", "A10"))
  expect_identical(dos$PESO, c(1.5, 2, 3))
  # Un valor que no cabe en un entero hace real la columna
  expect_identical(dos$GRANDE, c(2147483648, 1, 7))
  expect_identical(dos$SALDO, c(-5L, 3L, 1L))
  expect_identical(dos$ALTITUD, c(20L, 1500L, 30L))
  expect_identical(dos$NUMVIV, c("00001", "00002", "00009"))
  expect_identical(dos$CODIGO, c(5L, 12L, 7L))
  expect_identical(dos$VACIA, rep(NA_character_, 3))
  iter <- poblacion_preparar(function() list(a, b), "iter")
  expect_identical(iter$CODIGO, c("05", "12", "7"))
  expect_identical(iter$POBMAS, c(NA, 7L, NA))
})

test_that("decidir_conversion() decide con los valores de todas las tablas", {
  a <- data.frame(X = c("1", "2"), Y = c("01", "2"), Z = c("1.5", NA), stringsAsFactors = FALSE)
  b <- data.frame(X = "3", Y = "4", Z = "x", stringsAsFactors = FALSE)
  expect_identical(decidir_conversion(list(a, b)), c(X = "entero"))
  expect_identical(decidir_conversion(list(a, b), ceros = TRUE), c(X = "entero", Y = "entero"))
  expect_identical(decidir_conversion(list(a)), c(X = "entero", Z = "real"))
  expect_identical(decidir_conversion(list(a, b), texto = "x", medidas = "Y"), c(Y = "entero"))
  expect_identical(aplicar_conversion(a, c(X = "entero", Z = "real")),
                   data.frame(X = 1:2, Y = c("01", "2"), Z = c(1.5, NA), stringsAsFactors = FALSE))
})

test_that("la entidad por omision es Aguascalientes en la muestra, en el entorno y en las bases sin archivo nacional", {
  bases <- poblacion_bases()
  for (i in seq_len(nrow(bases))) {
    archivos <- poblacion_archivos(bases$programa[i], bases$year[i], bases$base[i])
    esperada <- if (bases$base[i] %in% c("muestra", "entorno") || !"00" %in% archivos$clave) "01" else "00"
    expect_identical(poblacion_estado_omision(bases$base[i], archivos), esperada,
                     info = paste(bases$programa[i], bases$year[i], bases$base[i]))
  }
  expect_identical(poblacion_estado_omision("muestra", poblacion_archivos("censo", 2020L, "muestra")), "01")
  # el entorno de 2020 tiene archivo nacional, pero no se descarga sin pedirlo
  expect_true("00" %in% poblacion_archivos("censo", 2020L, "entorno")$clave)
  expect_identical(poblacion_estado_omision("entorno", poblacion_archivos("censo", 2020L, "entorno")), "01")
  expect_identical(poblacion_estado_omision("entorno", poblacion_archivos("censo", 2010L, "entorno")), "01")
  expect_identical(poblacion_estado_omision("iter", poblacion_archivos("censo", 2020L, "iter")), "00")
  expect_message(
    poblacion_avisar_omision("muestra", poblacion_archivos("censo", 2020L, "muestra")),
    "se descarga la muestra de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" \\(32 archivos, 466 MB en total\\)\\."
  )
  expect_message(
    poblacion_avisar_omision("entorno", poblacion_archivos("censo", 2020L, "entorno")),
    "se descargan los datos de Aguascalientes. Para todo el pa\u00eds usa estado = \"nacional\" \\(archivo nacional de 129 MB\\)\\."
  )
})

test_that("los nombres de las columnas pasan a mayusculas antes de combinar las entidades", {
  colima <- data.frame(ENT = "06", ID_VIV = "060010000001", EDAD = "008", TAM_LOC = "1", stringsAsFactors = FALSE)
  mexico <- data.frame(ENT = "15", ID_VIV = "150010000001", EDAD = "030", tam_loc = "4", stringsAsFactors = FALSE)
  expect_warning(unida <- poblacion_preparar(function() list(colima, mexico), "muestra"), NA)
  expect_named(unida, c("ENT", "ID_VIV", "EDAD", "TAM_LOC"))
  expect_identical(unida$TAM_LOC, c(1L, 4L))
  expect_named(poblacion_preparar(function() list(mexico), "muestra"), c("ENT", "ID_VIV", "EDAD", "TAM_LOC"))
  # dos columnas que solo se distinguen por las mayusculas conservan sus nombres
  doble <- data.frame(ENT = "06", x = "1", X = "2", stringsAsFactors = FALSE)
  expect_named(nombres_mayusculas(doble), c("ENT", "x", "X"))
})

test_that("las marcas de los principales resultados se convierten en NA", {
  expect_identical(poblacion_faltantes("iter"), c("*", "N/D", "N/A"))
  expect_identical(poblacion_faltantes("ageb"), poblacion_faltantes("iter"))
  expect_identical(poblacion_faltantes("viviendas"), poblacion_faltantes("iter"))
  expect_identical(poblacion_faltantes("localidades"), c("*", "N/D", "N/A", "NA"))
  expect_null(poblacion_faltantes("entorno"))
  iter <- data.frame(ENTIDAD = "09", MUN = "002", LOC = c("0001", "0002", "0003"), POBFEM = c("12", "0", "*"),
                     REL_H_M = c("98.5", "N/A", "*"), PROM_HNV = c("2.1", "N/A", "N/D"), stringsAsFactors = FALSE)
  limpio <- poblacion_preparar(function() list(iter), "iter")
  expect_identical(limpio$REL_H_M, c(98.5, NA, NA))
  expect_identical(limpio$PROM_HNV, c(2.1, NA, NA))
  expect_identical(limpio$POBFEM, c(12L, 0L, NA))
  # la clase no depende de que la entidad tenga o no la marca
  sin_marca <- poblacion_preparar(function() list(iter[1, ]), "iter")
  expect_identical(class(sin_marca$REL_H_M), class(limpio$REL_H_M))
  # en las localidades, "NA" (no aplica) pasa a NA; "NE" y "NDAI" se conservan
  localidades <- data.frame(ENT = "09", REDAGUA = c("SI", "NA", "NE", "NDAI", "*", "N/D"), stringsAsFactors = FALSE)
  expect_identical(poblacion_preparar(function() list(localidades), "localidades")$REDAGUA,
                   c("SI", NA, "NE", "NDAI", NA, NA))
  # en el ITER, el texto "NA" no es una marca
  expect_identical(poblacion_preparar(function() list(localidades), "iter")$REDAGUA, c("SI", "NA", "NE", "NDAI", NA, NA))
})

test_that("poblacion_altitud() devuelve la altitud como numero en todos los casos", {
  iter <- data.frame(ENTIDAD = "02", MUN = "001", LOC = c("0001", "0002", "0003", "3280"),
                     NOM_LOC = c("Uno", "Dos", "Tres", "ARROYITO, EL"),
                     ALTITUD = c("0020", "00-2", "-003", NA), stringsAsFactors = FALSE)
  expect_warning(leida <- poblacion_altitud(iter), NA)
  expect_identical(leida$ALTITUD, c(20L, -2L, -3L, NA))
  expect_identical(leida[setdiff(names(leida), "ALTITUD")], iter[setdiff(names(iter), "ALTITUD")])
  # un valor que no es numero pasa a NA y la advertencia dice de que localidad es
  iter$ALTITUD[4] <- "54O"
  expect_warning(
    leida <- poblacion_altitud(iter),
    "La altitud de 1 localidad no es un n\u00famero y se devuelve como NA: 02-001-3280 ARROYITO, EL \\(\"54O\"\\)\\."
  )
  expect_identical(leida$ALTITUD, c(20L, -2L, -3L, NA))
  varias <- data.frame(ENTIDAD = "02", ALTITUD = paste0("x", 1:7), stringsAsFactors = FALSE)
  expect_warning(leida <- poblacion_altitud(varias), "La altitud de 7 localidades no es un n\u00famero .* y 2 m\u00e1s\\.")
  expect_identical(leida$ALTITUD, rep(NA_integer_, 7))
  # sin ningun valor (ITER de 1990), con decimales, ya numerica y sin la columna
  vacia <- data.frame(ENTIDAD = "06", ALTITUD = c(NA_character_, " "), stringsAsFactors = FALSE)
  expect_identical(poblacion_altitud(vacia)$ALTITUD, c(NA_integer_, NA_integer_))
  expect_identical(poblacion_altitud(data.frame(ALTITUD = c("10.5", "2"), stringsAsFactors = FALSE))$ALTITUD, c(10.5, 2))
  numerica <- data.frame(ALTITUD = c(1.5, 2))
  expect_identical(poblacion_altitud(numerica), numerica)
  sin_altitud <- data.frame(POBTOT = "5", stringsAsFactors = FALSE)
  expect_identical(poblacion_altitud(sin_altitud), sin_altitud)
})

test_that("poblacion_elegir_tabla() encuentra la tabla dentro del archivo descargado", {
  carpeta <- inegi_descomprimir(muestra("censo/muestra2000_06.zip"))
  withr::defer(unlink(carpeta, recursive = TRUE))
  expect_identical(basename(poblacion_elegir_tabla(carpeta, "dbf", "^per", "personas")), "PER_F06.DBF")
  expect_identical(basename(poblacion_elegir_tabla(carpeta, "dbf", "^viv|^vho", "viviendas")), "VHO_F06.DBF")
  expect_error(poblacion_elegir_tabla(carpeta, "dbf", "^hog", "hogares"),
               "No se encontr\u00f3 la tabla \"hogares\".*MIN_F06.DBF.*PER_F06.DBF.*VHO_F06.DBF")
  expect_error(poblacion_elegir_tabla(carpeta, "dbf"), "m\u00e1s de un archivo para la tabla de datos")
  expect_error(poblacion_elegir_tabla(carpeta, "csv"), "no contiene lo que se esperaba")

  # Una tabla repetida: se prefiere la menos anidada (la de un zip interno de
  # otra entidad queda en una carpeta); entre copias identicas, la primera; si
  # son distintas, el error dice el nombre del zip y la ruta de cada archivo
  repetida <- withr::local_tempdir()
  dir.create(file.path(repetida, "cpv95_12_dbf"))
  writeLines("a", file.path(repetida, "datgen95.dbf"))
  writeLines("b", file.path(repetida, "cpv95_12_dbf", "DATGEN95.DBF"))
  writeLines("c", file.path(repetida, "migint95.dbf"))
  expect_identical(basename(poblacion_elegir_tabla(repetida, "dbf", "^datgen", "personas")), "datgen95.dbf")
  copias <- withr::local_tempdir()
  for (sub in c("x", "y")) {
    dir.create(file.path(copias, sub))
    writeLines("a", file.path(copias, sub, "trpmue03.DBF"))
  }
  expect_identical(basename(poblacion_elegir_tabla(copias, "dbf", "^trpmue", "personas")), "trpmue03.DBF")
  writeLines("distinta", file.path(copias, "y", "trpmue03.DBF"))
  expect_error(
    poblacion_elegir_tabla(copias, "dbf", "^trpmue", "personas", archivo = "cpv2005_03_dbf.zip"),
    "m\u00e1s de un archivo para la tabla \"personas\" en el archivo descargado cpv2005_03_dbf.zip, que contiene: \"x/trpmue03.DBF\", \"y/trpmue03.DBF\""
  )

  # En los zip de datos abiertos se descartan diccionario, catalogos y metadatos
  abiertos <- inegi_descomprimir(muestra("censo/iter2020_06.zip"))
  withr::defer(unlink(abiertos, recursive = TRUE))
  expect_identical(basename(poblacion_elegir_tabla(abiertos, "csv")), "conjunto_de_datos_iter_06CSV20.csv")
})

test_that("las tablas de bases y programas son coherentes", {
  bases <- poblacion_bases()
  programas <- poblacion_programas()
  # Cada base se reconoce por el titulo y la descripcion, o por la ruta
  expect_true(all(!is.na(bases$reconoce) | !is.na(bases$ruta)))
  expect_identical(anyDuplicated(bases[, c("programa", "year", "base")]), 0L)
  for (programa in unique(bases$programa)) {
    expect_true(all(bases$year[bases$programa == programa] %in% programas[[programa]]$years), info = programa)
  }
  expect_false(anyNA(poblacion_nombre_base(unique(bases$base))))
  # Una base que el registro agregue despues no tiene nombre propio en los mensajes
  expect_identical(poblacion_nombre_base("nueva"), "la base \"nueva\"")
  expect_true(all(nzchar(bases$titulo)))
  muestra <- function(programa, year) {
    bases$titulo[bases$programa == programa & bases$year == year & bases$base == "muestra"]
  }
  expect_identical(muestra("censo", 1990), "Muestra (extracto del 10 % de las viviendas)")
  expect_identical(muestra("censo", 2000), "Muestra (cuestionario ampliado)")
  expect_identical(muestra("conteo", 1995), "Muestra (encuesta del Conteo, cuestionario ampliado)")
  expect_identical(muestra("conteo", 2005), "Muestra (extracto del 10 % de las viviendas)")
  expect_identical(muestra("intercensal", 2015), "Muestra (microdatos de la encuesta)")
  # Ningun año pertenece a dos programas
  expect_identical(anyDuplicated(unlist(lapply(programas, function(p) p$years))), 0L)
})

test_that("poblacion_archivos() devuelve una tabla vacia si la base no existe o no esta en el registro", {
  columnas <- c("clave", "formato", "tamano", "bytes", "url")
  for (caso in list(c(1990, "ageb"), c(2000, "localidades"), c(2010, "viviendas"))) {
    archivos <- poblacion_archivos("censo", as.integer(caso[1]), caso[2])
    expect_identical(nrow(archivos), 0L, info = paste(caso, collapse = " "))
    expect_named(archivos, columnas)
  }
  expect_named(poblacion_archivos("censo", 2010L, "iter"), columnas)
})

test_that("registro_url() arma la direccion con la base del sitio", {
  filas <- data.frame(
    ruta = c("/programas/ccpv/2010/microdatos/iter/00_nacional_2010_iter", ""),
    sufijo = c("_dbf.zip", ""),
    url = c("https://www.inegi.org.mx/otra", "http://www.inegi.org.mx/app/cuadro"),
    stringsAsFactors = FALSE
  )
  withr::local_options(importinegi.base = "http://127.0.0.1:9999")
  expect_identical(registro_url(filas), c(
    "http://127.0.0.1:9999/contenidos/programas/ccpv/2010/microdatos/iter/00_nacional_2010_iter_dbf.zip",
    "http://www.inegi.org.mx/app/cuadro"
  ))
})

test_that("el registro del paquete tiene las columnas que usan las funciones", {
  registro <- registro_inegi()
  expect_true(all(c("proyecto", "edicion", "titulo", "descripcion", "formato", "sufijo",
                    "tamano", "bytes", "ruta", "url") %in% names(registro)))
  expect_gt(nrow(registro), 1000)
  expect_match(registro_generado(), "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  withr::local_options(importinegi.registro_archivos = registro[1:3, ])
  expect_identical(nrow(registro_inegi()), 3L)
})

test_that("tamano_texto() resume los bytes de una descarga", {
  expect_identical(tamano_texto(500), "1 KB")
  expect_identical(tamano_texto(300 * 1024), "300 KB")
  expect_identical(tamano_texto(2.5 * 1024^2), "2.5 MB")
  expect_identical(tamano_texto(c(200, 145.4) * 1024^2), "345 MB")
  expect_identical(tamano_texto(c(1.5 * 1024^3, NA)), "1.5 GB")
})

test_that("sumar_bytes() suma bytes enteros, para que el total no dependa de la plataforma", {
  expect_identical(sumar_bytes(c(1.4, 1.4, NA)), 2)
  expect_identical(sumar_bytes(numeric()), 0)
  # La muestra de la Encuesta Intercensal 2015 suma justo 813.95 MB: con los
  # bytes con decimales, el redondeo a un decimal cambiaba entre plataformas
  bytes <- poblacion_archivos("intercensal", 2015L, "muestra")$bytes
  expect_identical(sumar_bytes(bytes) %% 1, 0)
  expect_identical(round(sumar_bytes(bytes) / 1024^2, 1), 813.9)
  expect_identical(tamano_texto(bytes), "814 MB")
})

test_that("leer_tabla() entrega en UTF-8 el texto de los DBF", {
  # iter_06: texto en Latin-1 sin pagina de codigos declarada
  carpeta <- inegi_descomprimir(muestra("censo/iter_06.zip"))
  withr::defer(unlink(carpeta, recursive = TRUE))
  archivo <- buscar_archivos(carpeta, extension = "dbf")
  expect_identical(dbf_codificacion(archivo), NA_character_)
  crudo <- foreign::read.dbf(archivo, as.is = TRUE)
  expect_false(all(validUTF8(crudo$NOM_LOC)))
  leido <- leer_tabla(archivo)
  expect_true(all(validUTF8(leido$NOM_LOC)))
  expect_identical(leido$NOM_LOC[5], "Ciudad de Armer\u00eda")
  expect_identical(leido$POBTOT, crudo$POBTOT)

  # localidades_06: el encabezado declara la pagina de codigos 850
  carpeta850 <- inegi_descomprimir(muestra("censo/localidades_06.zip"))
  withr::defer(unlink(carpeta850, recursive = TRUE))
  archivo850 <- buscar_archivos(carpeta850, extension = "dbf")
  expect_identical(dbf_codificacion(archivo850), "CP850")
  expect_identical(leer_tabla(archivo850)$NOM_LOC, c("El Para\u00edso", "Rinc\u00f3n de L\u00f3pez"))
})

test_that("poblacion_descomprimir() extrae solo la tabla pedida cuando puede decidir cual es", {
  zip <- muestra("intercensal/muestra2025_00.zip")
  carpeta <- poblacion_descomprimir(zip, "csv", poblacion_tablas("intercensal", 2025L, "muestra")[["migrantes"]])
  withr::defer(unlink(carpeta, recursive = TRUE))
  expect_identical(list.files(carpeta, recursive = TRUE), "migrantes00.csv")
  # El diccionario del zip no cuenta como candidato
  expect_identical(poblacion_tabla_en_lista(c("Personas01.CSV", "diccionario_personas01.csv"), "csv", "persona"),
                   "Personas01.CSV")
  # Con zip dentro del zip, o sin un candidato unico, se descomprime todo
  expect_identical(poblacion_tabla_en_lista(c("datgen95.dbf", "cpv95_12_dbf.zip"), "dbf", "^datgen"), NA_character_)
  expect_identical(poblacion_tabla_en_lista(c("Personas01.CSV", "Personas01_b.csv"), "csv", "persona"), NA_character_)
  expect_identical(poblacion_tabla_en_lista(character(), "csv"), NA_character_)
  # Se prefiere la tabla menos anidada y la de conjunto_de_datos
  expect_identical(poblacion_tabla_en_lista(c("x/TR_PERSONA01.CSV", "TR_PERSONA01.CSV"), "csv", "persona"),
                   "TR_PERSONA01.CSV")
  expect_identical(poblacion_tabla_en_lista(c("iter/conjunto_de_datos/a.csv", "iter/diccionario_de_datos/b.csv",
                                              "iter/metadatos/c.csv"), "csv"),
                   "iter/conjunto_de_datos/a.csv")
  todo <- poblacion_descomprimir(muestra("censo/muestra2000_06.zip"), "dbf", NULL)
  withr::defer(unlink(todo, recursive = TRUE))
  expect_gt(length(list.files(todo, recursive = TRUE)), 1L)
})

test_that("poblacion_archivos() reconoce las cuatro formas de describir los archivos del registro", {
  base <- registro_paquete()$archivos[0, ]
  fila <- function(proyecto, edicion, titulo, ruta, formato = "csv", descripcion = "Descarga") {
    data.frame(proyecto = proyecto, edicion = edicion, id_api = 1L, id_archivo = "1", titulo = titulo,
               descripcion = descripcion, anio = edicion, formato = formato,
               sufijo = if (formato %in% c("xls", "xlsx")) paste0(".", formato) else paste0("_", formato, ".zip"),
               tamano = "1 MB", bytes = 1024^2, ruta = ruta, url = NA_character_, stringsAsFactors = FALSE)
  }
  registro <- rbind(
    base,
    fila("eic", 2015L, "\u00a0M\u00e9xico \u00a0\u00a0\u00a0", "/programas/intercensal/2015/microdatos/eic2015_15"),
    fila("eic", 2015L, "Colima", "/programas/intercensal/2015/microdatos/eic2015_06"),
    fila("eic", 2015L, "Descriptor de archivos (FD)", "/programas/intercensal/2015/doc/eic2015_fd", "xls"),
    fila("eic", 2025L, "Encuesta Intercensal|Bases de datos|Colima", "/programas/eic/2025/microdatos/eic2025_micro_06"),
    fila("eic", 2025L, "Encuesta Intercensal|Documentaci\u00f3n de la base de datos|Clasificaciones (CSV)",
         "/programas/eic/2025/microdatos/889463931966"),
    fila("eic", 2025L, "Principales resultados por localidad de 50 000 y m\u00e1s habitantes|Base de datos",
         "/programas/eic/2025/microdatos/eic2025_micro_105", "xlsx")
  )
  attr(registro, "generado") <- "2026-11-22"
  withr::local_options(importinegi.registro_archivos = registro)
  expect_identical(poblacion_archivos("intercensal", 2015L, "muestra")$clave, c("06", "15"))
  expect_identical(poblacion_archivos("intercensal", 2025L, "muestra")$clave, "06")
  resultados <- poblacion_archivos("intercensal", 2025L, "resultados")
  expect_identical(resultados$clave, "00")
  expect_identical(resultados$formato, "xlsx")
})
