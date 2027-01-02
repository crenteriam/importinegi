# Pruebas de lo que comparten los censos de gobierno (R/gobierno.R) y que no depende
# de los archivos de uno solo. La lectura completa se prueba en test-cngmd.R,
# test-cnge.R, test-cngspspe.R, test-cndhe.R, test-cndhf.R, test-cntaippdpe.R y
# test-cntaippdpf.R.

# Archivo de texto con las lineas indicadas, en UTF-8 y con BOM, como los del INEGI.
# Con `pagina`, en esa pagina de codigos y sin BOM
documento <- function(..., pagina = NULL, entorno = parent.frame()) {
  archivo <- withr::local_tempfile(fileext = ".csv", .local_envir = entorno)
  texto <- enc2utf8(paste0(c(...), "\r\n", collapse = ""))
  writeBin(if (is.null(pagina)) {
    c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(texto))
  } else {
    as.raw(match(utf8ToInt(texto), texto_pagina(pagina)) - 1L)
  }, archivo)
  archivo
}

# Indice de las ediciones que no lo traen --------------------------------------------

test_that("gobierno_descripciones() reconoce las formas en que el diccionario nombra cada tabla", {
  archivo <- documento(
    "\"Tabla: secc_i_tr_m6_2019 (Principal)\",,,",
    "\"Censo Nacional de \nTransparencia 2017\nTema: Recursos humanos\",,,",
    # Con salto de linea, comillas y un parentesis dentro de la descripcion
    "\"Archivo: PERSO_OG.dbf (Contiene el personal,\nseg\u00fan \"\"sexo\"\" (mayo - julio 2017).)\",,,",
    "1,ENTIDAD,Clasificaci\u00f3n,Car\u00e1cter",
    # Sin dos puntos, con dos espacios (uno de ellos duro) y en otra columna
    ",\"Archivo AS_INTGU.dbf\u00a0 (Contiene las asociaciones )\",,",
    # Sin extension, y sin el parentesis que cierra la descripcion
    "Archivo: AUTO_AUX (Contiene las autoridades auxiliares (abril-octubre 2011).,,,",
    # Valores de una variable, que no son el nombre de una tabla
    ",,Archivo de Tr\u00e1mite,Archivo Hist\u00f3rico (cerrado)",
    # Las siglas del censo con la edicion se quitan, como en el nombre de la tabla
    "Archivo: SOL_RECI_cntaippdpf2017.csv (Contiene las solicitudes.),,,"
  )
  descripciones <- gobierno_descripciones(archivo, "cntaippdpf")
  expect_identical(descripciones$tabla, c("secc_i_tr_m6_2019", "perso_og", "as_intgu", "auto_aux", "sol_reci"))
  expect_identical(descripciones$texto, c(
    "Principal", "Contiene el personal, seg\u00fan \"sexo\" (mayo - julio 2017).", "Contiene las asociaciones",
    "Contiene las autoridades auxiliares (abril-octubre 2011).", "Contiene las solicitudes."
  ))
  # Sin diccionario, o con uno que no se puede leer, no hay descripciones
  expect_identical(nrow(gobierno_descripciones(character())), 0L)
  expect_identical(nrow(gobierno_descripciones(NULL)), 0L)
  expect_identical(nrow(gobierno_descripciones(tempfile())), 0L)
})

test_that("una descripcion que no va entre comillas se lee completa aunque traiga comas", {
  # Tres diccionarios del CNGSPSPE de 2018. En uno, ademas, unas comillas sin cerrar
  # juntan en una celda todo lo que sigue
  lineas <- c(
    "\"Censo Nacional de Gobierno 2018", "Tema: Protecci\u00f3n de derechos humanos\"",
    "Archivo: PROTDEHU.dbf (Contiene la protecci\u00f3n de los derechos humanos, en el a\u00f1o 2017.)",
    "N\u00fam.de campo,Nombre de la columna,Descripcion,,\"Rango", "(Los valores NA, NSS y ND)\"", "1,ENTIDAD,Entidad (clave),Car\u00e1cter,2",
    "7,ACINFO5,,Car\u00e1cter,3,,No se sabe,\"1, NA, NSS, ND,",
    "\"Censo Nacional de Gobierno 2018", "Tema: Protecci\u00f3n de derechos humanos\"",
    "Archivo: QUEJDEHU.dbf (Contiene las quejas (de las personas), seg\u00fan tipo),,,", "1,ENTIDAD,Entidad,Car\u00e1cter,2",
    # Una que no trae comas se lee de su celda, como siempre
    "Archivo: CENTRODH.dbf (Contiene los centros),1,2,(otra celda)"
  )
  for (pagina in list(NULL, "CP1252", "CP850")) {
    descripciones <- gobierno_descripciones(documento(lineas, pagina = pagina), "cngspspe")
    texto <- function(tabla) descripciones$texto[match(tabla, descripciones$tabla)]
    expect_identical(texto("protdehu"), "Contiene la protecci\u00f3n de los derechos humanos, en el a\u00f1o 2017.")
    expect_identical(texto("quejdehu"), "Contiene las quejas (de las personas), seg\u00fan tipo")
  }
})

test_that("el diccionario se lee igual en cualquier codificacion", {
  lineas <- c(
    "\"Archivo: PERSO_OG.dbf (Contiene al personal que ten\u00eda la instituci\u00f3n, seg\u00fan r\u00e9gimen de contrataci\u00f3n.)\",,,",
    "1,ENTIDAD,Clasificaci\u00f3n de los municipios,Car\u00e1cter", "2,ANIO,A\u00f1o de la informaci\u00f3n,Num\u00e9rico"
  )
  esperado <- "Contiene al personal que ten\u00eda la instituci\u00f3n, seg\u00fan r\u00e9gimen de contrataci\u00f3n."
  archivos <- c(documento(lineas), documento(lineas, pagina = "CP1252"), documento(lineas, pagina = "CP850"))
  # Escrito en la pagina de Windows, leido como la de DOS y guardado en UTF-8: el dano
  # que traen los catalogos del censo de derechos humanos estatal de 2018 y 2019
  bytes <- readBin(archivos[2], "raw", n = file.size(archivos[2]))
  archivos <- c(archivos, documento(sub("\r\n$", "", texto_de_pagina(rawToChar(bytes), "CP850"))))
  for (archivo in archivos) {
    expect_identical(gobierno_descripciones(archivo)$texto, esperado)
  }
  # Cada diccionario se decide aparte: un tema puede traer dos
  expect_identical(gobierno_descripciones(archivos)$texto, rep(esperado, 4))
})

test_that("el indice reconoce las tablas que el diccionario nombra de otra forma", {
  archivo <- documento(
    "Archivo: QUEJA_R.dbf (Contiene las quejas recibidas.)", "Archivo: SANCIONE.dbf (Contiene las sanciones.)",
    # El INEGI repite la descripcion de algunas tablas
    "Archivo: SANCIONE.dbf (Contiene las sanciones.)", "Archivo: RECHUMAN.dbf (Contiene el personal.)",
    "Archivo: EJER_FNC.dbf (Contiene el ejercicio de la funci\u00f3n.)"
  )
  indice <- function(tablas, programa, year) gobierno_indice_diccionario(tablas, archivo, programa, year)$CONTENIDO
  expect_identical(
    gobierno_indice_diccionario(c("queja_ir", "sancione", "otra"), archivo, "cngmd", 2011),
    data.frame(TABLA = c("queja_ir", "sancione", "otra"),
               CONTENIDO = c("Contiene las quejas recibidas.", "Contiene las sanciones.", NA))
  )
  # El otro nombre solo vale en su censo y su edicion
  expect_identical(indice("queja_ir", "cngmd", 2013), NA_character_)
  expect_identical(indice("queja_ir", "cndhe", 2017), NA_character_)
  expect_identical(indice(c("rechuman_da1", "sancione"), "cngmd", 2019), c("Contiene el personal.", "Contiene las sanciones."))
  # Una tabla dividida en partes tiene la misma descripcion en todas
  expect_identical(indice(paste0("ejer_fn", 1:2), "cngmd", 2013), rep("Contiene el ejercicio de la funci\u00f3n.", 2))
  expect_identical(indice(paste0("ejer_fn", c(1, 6)), "cngmd", 2015), rep("Contiene el ejercicio de la funci\u00f3n.", 2))
  expect_length(gobierno_otro_nombre("cndhe", 2018), 0)
  expect_identical(indice(character(), "cngmd", 2015), character())
})

test_that("si el diccionario no se puede extraer, las tablas se devuelven sin descripcion", {
  censo_local()
  extraer <- gobierno_extraer
  local_mocked_bindings(gobierno_extraer = function(zip, filas) {
    if (any(filas$tipo == "diccionario")) {
      detener("No se pudo extraer.")
    }
    extraer(zip, filas)
  })
  tablas <- suppressMessages(cngmd(2013, "administracion", "recursos", tabla = c("sis_oper", "rec_mate")))
  expect_named(tablas, c("sis_oper", "rec_mate"))
  expect_identical(attr(tablas, "indice")$CONTENIDO, c(NA_character_, NA_character_))
})

# Tablas y diccionarios con otra forma ----------------------------------------------------

test_that("una tabla separada con tabuladores se lee con su separador", {
  con_tabuladores <- documento("id\tnombre\ttotal", "1\tUNO, DOS\t10", "2\t\"TRES\"\t20")
  datos <- gobierno_leer_csv(con_tabuladores)
  expect_named(datos, c("id", "nombre", "total"))
  expect_identical(datos$nombre, c("UNO, DOS", "TRES"))
  # Una tabla de una sola columna no se vuelve a leer, aunque sus celdas traigan tabuladores
  expect_named(gobierno_leer_csv(documento("nombre", "UNO\t", "DOS")), "nombre")
  # Ni una separada con comas que trae un tabulador en el nombre de una columna
  expect_identical(length(gobierno_leer_csv(documento("id,\"nombre\t\"", "1,UNO"))), 2L)
  # Si el archivo esta cortado, se avisa una sola vez
  cortado <- documento("id\tnombre", paste0(1:9, "\tUNO"), "10\t\"DOS")
  expect_warning(
    expect_identical(names(gobierno_leer_csv(cortado, "prootros")), c("id", "nombre")),
    "El archivo de la tabla \"prootros\" termina con un registro incompleto"
  )
})

test_that("el diccionario se asigna a la tabla que nombra de otra forma", {
  de <- function(archivo, tablas, ...) gobierno_tabla_diccionario(archivo, tablas, ...)
  tablas <- c("climatic", "munclima")
  expect_identical(de("diccionario_de_datos_muclima_cnge2024.csv", tablas, "cnge", 2024), "munclima")
  expect_identical(de("diccionario_de_datos_climatic_cnge2024.csv", tablas, "cnge", 2024), "climatic")
  # El otro nombre solo vale en su censo y su edicion
  expect_identical(de("diccionario_de_datos_muclima_cnge2025.csv", tablas, "cnge", 2025), "muclima")
  expect_identical(de("diccionario_de_datos_muclima_cndhe2024.csv", tablas, "cndhe", 2024), "muclima")
})

# Tablas que reunen varias preguntas ----------------------------------------------------

test_that("una tabla reune varias preguntas si su columna ESTRUCTU tiene mas de un valor", {
  varias <- function(...) gobierno_varias_preguntas(data.frame(..., stringsAsFactors = FALSE))
  expect_true(varias(ESTRUCTU = c(2050L, 2060L)))
  expect_true(varias(ESTRUCTU = c("2050", NA, "2060")))
  expect_false(varias(ESTRUCTU = c(2050L, 2050L)))
  expect_false(varias(ESTRUCTU = c(2050L, NA)))
  expect_false(varias(ESTRUCTU = c(NA, NA)))
  # Otra columna cuyo nombre empieza igual no cuenta
  expect_false(varias(ESTRUCTURA = 1:2))
  expect_false(varias(TT_PERSO = 1:2))
})

test_that("el aviso nombra el catalogo que describe las preguntas, si el tema lo trae", {
  aviso <- function(...) avisos(gobierno_avisar_preguntas("rec_huma", 2015, ...))
  expect_match(aviso(c("sexo", "estructu")), "cada fila, y el cat\u00e1logo \"estructu\" la describe[.] Elige")
  expect_match(aviso(c("estruct", "sexo")), "cada fila, y el cat\u00e1logo \"estruct\" la describe[.] Elige")
  expect_match(aviso(c("sexo", "estructura")), "a qu\u00e9 pregunta pertenece cada fila[.] Elige una pregunta antes de sumar[.]")
  expect_length(avisos(gobierno_avisar_preguntas(character(), 2015, "estructu")), 0)
  # Con una columna distinta en cada tabla (cngspspe(), 2011) y sin todos sus catalogos
  varias <- avisos(gobierno_avisar_preguntas(c("rec_hum", "rec_mat"), 2011, "c_tot_pe", c("C_TOT_PE", "CTRL_TOT")))
  expect_match(varias, "pertenece cada fila: C_TOT_PE en \"rec_hum\", CTRL_TOT en \"rec_mat\"[.] Elige una pregunta antes de sumar[.]")
})

# Claves que vienen con su total y con su desglose ---------------------------------------

# Columnas de una tabla con las claves indicadas y, en cada fila, la cantidad
con_claves <- function(claves, ...) {
  datos <- data.frame(ENTIDAD = "01", CLAVES = claves, ..., stringsAsFactors = FALSE)
  gobierno_columnas_desglose(datos, "ENTIDAD")
}
delitos <- c(10100, 20600, 20601, 20602, 20699, 99999)

test_that("las claves con su total y su desglose se reconocen por su forma", {
  cantidades <- c(24, 6, 3, 2, 1, 10)
  expect_identical(con_claves(delitos, TOTAL = cantidades), c(CLAVES = 100L))
  # Tambien como texto, con siglas y en cualquier orden
  expect_identical(con_claves(as.character(delitos[6:1]), TOTAL = as.character(cantidades[6:1])), c(CLAVES = 100L))
  expect_identical(con_claves(c(delitos, delitos), TOTAL = c(cantidades, rep("NSS", 6))), c(CLAVES = 100L))
  expect_identical(con_claves(c(as.character(delitos), "NA", NA), TOTAL = c(cantidades, 0, 0)), c(CLAVES = 100L))
  # Claves de seis digitos, y una que no se desglosa
  expect_identical(con_claves(c(delitos, 999999, 100100), TOTAL = c(cantidades, 5, 7)), c(CLAVES = 100L))
  # Un total que no llega a la suma en unas cuantas filas
  expect_identical(con_claves(c(delitos, 30100, 30101, 30102, 40100, 40101, 40102), TOTAL = c(cantidades, 5, 3, 2, 1, 1, 1)), c(CLAVES = 100L))
  # Se revisa cada columna de cantidades: basta con una
  expect_identical(con_claves(delitos, BIENJURI = c(1, 2, 2, 2, 2, 9), TOTAL = cantidades), c(CLAVES = 100L))
})

test_that("otras columnas con numeros de cinco digitos no se confunden con esas claves", {
  cantidades <- c(24, 6, 3, 2, 1, 10)
  # Sin desglose, sin el total de uno, con menos de cinco claves o con otro numero de digitos
  expect_length(con_claves(c(10100, 20600, 30100, 40100, 50100, 99999), TOTAL = cantidades), 0)
  expect_length(con_claves(c(10100, 20601, 20602, 20699, 30100, 99999), TOTAL = cantidades), 0)
  # Con un total de mas arriba solo en un grupo, ninguna regla sirve para sumar
  expect_length(con_claves(c(10000, 10100, 10200, 20600, 20601, 20602), TOTAL = c(9, 5, 4, 6, 4, 2)), 0)
  expect_length(con_claves(delitos[1:4], TOTAL = cantidades[1:4]), 0)
  expect_length(con_claves(delitos / 100, TOTAL = cantidades), 0)
  expect_length(con_claves(delitos * 100, TOTAL = cantidades), 0)
  # Codigos postales, claves de municipio y la columna de las preguntas
  expect_length(con_claves(c(20000, 20010, 20020, 21300, 21301, 21410), TOTAL = cantidades), 0)
  municipios <- data.frame(UBIC_GEO = as.character(delitos), ESTRUCTU = delitos, TOTAL = cantidades)
  expect_length(gobierno_columnas_desglose(municipios, "UBIC_GEO"), 0)
  # Una lista de respuestas de si o no no trae nada que sumar
  expect_length(con_claves(delitos, RENSNN1 = c(1, 1, 1, 2, 1, 1)), 0)
  expect_length(con_claves(c(delitos, delitos), BIENJURI = rep(c(1, 2, 2, 2, 2, 9), 2), RNSNNI1 = c(rep(1, 6), rep(0, 6))), 0)
  expect_length(con_claves(delitos, TOTAL = 0), 0)
  expect_length(con_claves(delitos), 0)
  expect_length(gobierno_columnas_desglose(data.frame()), 0)
})

# Tramites del registro publico (cnge(), 2021 y 2022): 10000 es la suma de 10100 a 19900, y
# 10100, la de 10101 a 10109
tramites <- c(10000, 10100, 10101, 10102, 10109, 10200, 19900, 20000, 20100, 20200, 30000)

test_that("las claves con un nivel mas se distinguen de las demas", {
  cantidades <- c(20, 9, 4, 3, 2, 6, 5, 7, 3, 4, 8)
  expect_identical(con_claves(tramites, TOTAL = cantidades), c(CLAVES = 10000L))
  expect_identical(con_claves(rev(as.character(tramites)), TOTAL = as.character(rev(cantidades))), c(CLAVES = 10000L))
  # Solo con los dos niveles de arriba, y con las que terminan en 999 (cngmd(), 2021)
  expect_identical(con_claves(c(10000, 10100, 10200, 19999, 20000), TOTAL = c(12, 5, 4, 3, 7)), c(CLAVES = 10000L))
  # Un total que no llega por poco a la suma de sus partes (2022)
  expect_identical(con_claves(tramites, TOTAL = c(1995, 900, 400, 300, 200, 600, 500, 699, 300, 400, 8)), c(CLAVES = 10000L))
  # Respuestas de si o no
  expect_length(con_claves(tramites, RENSNN1 = rep(1, 11)), 0)
  # Cada parte se cuenta una vez: 10101 ya esta en 10100
  expect_identical(tramites[gobierno_partes_desglose(tramites, 10000L)], c(10100, 10200, 19900, 20100, 20200))
  expect_identical(tramites[gobierno_partes_desglose(tramites, 100L)], c(10101, 10102, 10109))
})

test_that("el aviso explica las claves con las de la primera tabla", {
  aviso <- function(...) avisos(gobierno_avisar_desglose(...))
  expect_identical(aviso(list(m2p68 = c(TIPDELIT_B = 100L)), list("100" = delitos)), paste0(
    "En \"m2p68\", algunas claves de TIPDELIT_B vienen con su total y con su desglose: 20600 es la suma de 20601 a 20699. ",
    "Para sumar, usa solo las que terminan en 00 o en 999.\n"
  ))
  tres <- list(uno = c(FALTCIVI_C = 100L), dos = c(TIPDELIT_E = 100L), tres = c(TIPDELIT_E = 100L))
  varias <- aviso(tres, list("100" = c("10100", "NA", "10302", "10300", "10301")))
  expect_match(varias, "^En \"uno\", \"dos\" y \"tres\", algunas claves de FALTCIVI_C y TIPDELIT_E vienen .* 10300 es la suma de 10301 y 10302[.]")
  expect_length(aviso(list(), list()), 0)
  # Las que se suman con otra regla van en otro mensaje
  dos <- aviso(list(uno = c(SERVTRAM_A = 10000L), dos = c(TIPDELIT_E = 100L)), list("10000" = tramites, "100" = delitos))
  expect_length(dos, 2)
  expect_match(dos[1], "^En \"dos\", algunas claves de TIPDELIT_E .* terminan en 00 o en 999[.]")
  expect_identical(dos[2], paste0(
    "En \"uno\", algunas claves de SERVTRAM_A vienen con su total y con su desglose: 10000 es la suma de 10100 a 19900. ",
    "Para sumar, usa solo las que terminan en 0000.\n"
  ))
  # Solo desde 2017 y en los cuatro censos que las traen
  expect_true(gobierno_con_desglose("cngmd", 2017) && gobierno_con_desglose("cnge", 2025) && gobierno_con_desglose("cngspspe", 2020))
  expect_true(gobierno_con_desglose("cnije", 2017))
  expect_false(gobierno_con_desglose("cngspspe", 2016) || gobierno_con_desglose("cnije", 2016) || gobierno_con_desglose("cndhe", 2020))
})

# Telefonos ------------------------------------------------------------------------------

test_that("los telefonos se devuelven como texto en los censos que los traen", {
  datos <- data.frame(
    telefo1 = c("5500000001", "5500000002"), extenci1 = c("12", "3456"), ad_tel = c("5500001", NA),
    ad_lada = c("55", "55"), sistelef_d = c("1", "0"), accinfo_num_telefonico = c("3", "4"), total = c("7", "8"),
    stringsAsFactors = FALSE
  )
  for (programa in c("cngmd", "cndhf", "cndhe", "cnge", "cnije", "cntaippdpe", "cntaippdpf")) {
    listo <- gobierno_preparar(datos, programa)
    for (columna in c("telefo1", "extenci1", "ad_tel", "ad_lada")) {
      expect_identical(listo[[columna]], datos[[columna]], info = paste(programa, columna))
    }
    # Las cantidades de telefonos y de solicitudes siguen siendo numeros
    for (columna in c("sistelef_d", "accinfo_num_telefonico", "total")) {
      expect_type(listo[[columna]], "integer")
    }
  }
})
